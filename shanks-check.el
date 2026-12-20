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
;; rules/pony-0.78.rules and compiled from there (see shanks-rules.el):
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
(defvar shanks-intrinsics)

;;; Capabilities

;; The capabilities' deny matrix (`shanks-check-deny'), the members of
;; capability sets (`shanks-check-capability-sets'), and the checker's
;; judgments and rules are in rules/pony-0.78.rules, which is their
;; source: this compiles them, with the helpers in this file as the
;; operations they name.
(shanks-rules-include "rules/pony-0.78.rules"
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
  :operations ((bool . shanks-check-bool) (cap-members . shanks-check-cap-members) (cap-of . shanks-check-cap-of)
               (consume-type . shanks-check-consume-type) (entity . shanks-check-entity)
               (eph . shanks-check-eph) (find-method . shanks-check-find-method)
               (literal-fits . shanks-check-literal-fits) (method-kind . shanks-method-kind)
               (method-name . shanks-method-name) (method-params . shanks-method-params)
               (method-partial . shanks-method-partial) (method-tparams . shanks-method-tparams)
               (nominal-sub-p . shanks-check--nominal-sub-rules) (none . shanks-check-none)
               (receiver-cap . shanks-check-receiver-cap) (resolve . shanks-check-resolve)
               (series-p . shanks-check-series-p) (series-add . shanks-check-series-add)
               (series-tracks-eph . shanks-check-series-tracks-eph)
               (signature . shanks-check-signature) (unknown-p . shanks-check-unknown-p)
               (var-name . shanks-check-var-name) (var-type . shanks-check-var-type)
               (with-cap . shanks-check-with-cap) (type-string . shanks-check-type-string)))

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
;; reject good programs, and says so where it does: viewpoints other
;; than `this->' (the S-Arrow rules), type parameters constrained by a
;; tuple, and, outside these rules, the soundness of what lambdas and
;; object literals capture.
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
  (list 'series (nth 1 series) (append (nth 2 series) (list op)) (nth 3 series)))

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

(defun shanks-check--compatible-caps (a aeph b beph) (shanks-check-compatible-caps a aeph b beph))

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
(defun shanks-check--dontcare-type () shanks-check-dontcare)

(defun shanks-check-cap (type)
  (shanks-case type
    ((nom _ _ cap _) cap)
    ((param _ cap _) cap)))

(defun shanks-check-eph (type)
  (shanks-case type
    ((nom _ _ _ eph) eph)
    ((param _ _ eph) eph)))

(defun shanks-check-with-cap (type cap &optional eph)
  "TYPE with its capability set to CAP (and ephemerality to EPH)."
  (shanks-case type
    ((nom n a _ _) (list 'nom n a cap eph))
    ((param n _ _) (list 'param n cap eph))
    (((union isect tuple)@k . ts)
     (cons k (mapcar (lambda (ty) (shanks-check-with-cap ty cap eph)) ts)))
    (_ type)))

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
  "The type of `consume' of something of TYPE: ephemeral."
  (shanks-case type
    ((nom n a c '!) (list 'nom n a (car (shanks-check-cap-aliasing c '!)) nil))
    ((nom n a c _) (list 'nom n a c '^))
    ((param n (:pred shanks-check-series-p)@c _)
     (list 'param n (shanks-check-series-add c '(consume)) nil))
    ((param n c '!) (list 'param n (and c (car (shanks-check-cap-aliasing c '!))) nil))
    ((param n c _) (list 'param n c '^))
    (((union isect tuple)@k . ts) (cons k (mapcar #'shanks-check-consume-type ts)))
    ;; As ponyc: the viewpoint of the consumed right side.
    ((arrow l r) (list 'arrow l (shanks-check-consume-type r)))
    (_ type)))

(defun shanks-check-alias (type)
  "The type of a second reference to a value of TYPE."
  (shanks-case type
    ((nom n a c e) (list 'nom n a c (shanks-case e ('^ nil) ('! '!) (_ '!))))
    ((param n (:pred shanks-check-series-p)@c _)
     (list 'param n (shanks-check-series-add c '(alias)) nil))
    ((param n c e) (list 'param n c (shanks-case e ('^ nil) (_ '!))))
    (((union isect tuple)@k . ts) (cons k (mapcar #'shanks-check-alias ts)))
    ;; As ponyc: K->A is its own alias when K can only be val, box or tag;
    ;; otherwise the viewpoint of the aliased right side.
    ((arrow l r)
     (let ((lcs (shanks-check--possible-caps l)))
       (if (and lcs (cl-every (lambda (p) (memq (car p) '(val box tag))) lcs)) type
         (list 'arrow l (shanks-check-alias r)))))
    (_ type)))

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
  '("can't reassign to a let field"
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
    "specialization is unreachable because a previous guard matches all the same types"
    "specialization " "' has an iftype specialization but no default method"
    "Cannot consume a field on the left-hand side of an assignment.")
  "Errors that ponyc reports in its verify pass, after its expr pass (or
the start of those that name types).")
(defun shanks-check--verify-error-p (message)
  (cl-some (lambda (m) (string-prefix-p m message)) shanks-check--verify-errors))
(defvar shanks-check--errors nil "Errors found, newest first: (FILE LINE MESSAGE).")
(defvar shanks-check--entity nil "The entity being checked.")
(defvar shanks-check--method nil "The method being checked.")
(defvar shanks-check--file nil)
(defvar shanks-check--line nil)
(defvar shanks-check--tparams nil
  "Type parameters in scope: alist from name to constraint (a checker type or nil).")
(defvar shanks-check--tails nil
  "Nodes whose value is the method's result: a local read there is
consumed automatically, as ponyc does.")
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

(defun shanks-check-error (fmt &rest args)
  "Report an error at the current place.  ponyc says an assignment's
left side can't be assigned to only once, however many of its targets
can't be: so Shanks, once for a line.  Likewise ponyc stops checking an
assignment's consumed fields at the first that is used."
  (let ((e (list shanks-check--file shanks-check--line (apply #'format fmt args))))
    (unless (and (member (nth 2 e) '("left side must be something that can be assigned to"
                                     "Cannot reference consumed field or a field of the same type after consume or in any function called."))
                 (member e shanks-check--errors))
      (push e shanks-check--errors)))
  nil)

(defun shanks-check--short-name (name)
  "NAME without a package prefix: pkg.Type is Type."
  (let ((s (symbol-name name)))
    (if (string-match "\\.\\([^.]+\\)\\'" s) (intern (match-string 1 s)) name)))

(defvar shanks-check--package-entities nil
  "Hash table from a package to its own types: name to entity.")
(defvar shanks-check--package nil
  "The package whose code is being checked or whose type alias is being
expanded: its own types come first.")

(defvar shanks-check--file-uses nil
  "Hash table from a source file to its package aliases: alist from
the alias (a string) to the package it names.")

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
    (or qualified
        (and shanks-check--package shanks-check--package-entities
             (let ((own (gethash shanks-check--package shanks-check--package-entities)))
               (and own (gethash short own))))
        (gethash short shanks-check--entities))))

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
  "The capability of TYPE, a nominal type or type parameter."
  (shanks-case type
    ((nom _ _ cap _) cap)
    ((param name cap _) (or cap (shanks-check-param-cap name)))))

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

(defun shanks-check--expand-alias (entity targs cap eph)
  (if (memq entity shanks-check--expanding)
      shanks-check-unknown
    (let ((shanks-check--expanding (cons entity shanks-check--expanding)))
      (shanks-check--expand-alias-1 entity targs cap eph))))

(defun shanks-check--expand-alias-1 (entity targs cap eph)
  (let* ((names (mapcar #'car (shanks-entity-tparams entity)))
         ;; The alias's names are its own package's.
         (shanks-check--package (shanks-entity-package entity))
         (shanks-check--tparams (append (mapcar (lambda (n) (cons n nil)) names)
                                        shanks-check--tparams))
         (body (shanks-check-resolve (shanks-entity-alias entity) t)))
    (setq body (shanks-check-subst body (cl-mapcar #'cons names targs)))
    (shanks-check--apply-cap body cap eph)))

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
  "The method NAME of TYPE, as (METHOD ENTITY . SUBST), or nil."
  (shanks-case type
    ((nom n args _ _)
     (let ((e (shanks-check-entity n)))
       (when e
         (shanks-check--find-in-entity e (shanks-check--entity-subst e args) name nil))))
    ;; Through its constraint; a loop of constraints (A: B, B: A) gives
    ;; no methods, as ponyc.
    ((param n _ _)
     (let ((c (cdr (assq n shanks-check--tparams))))
       (and c (not (memq n shanks-check--finding-in))
            (let ((shanks-check--finding-in (cons n shanks-check--finding-in)))
              (shanks-check-find-method c name)))))
    ;; In an intersection, prefer a single type's method to one that a
    ;; union of types (such as Unsigned) only has in each of its members.
    ((isect . ts) (cl-some (lambda (x) (shanks-check-find-method x name))
                             (append (cl-remove-if (lambda (x) (eq (car-safe x) 'union)) ts)
                                     (cl-remove-if-not (lambda (x) (eq (car-safe x) 'union)) ts))))
    ((union . ts)
     (let ((found (mapcar (lambda (x) (shanks-check-find-method x name)) ts)))
       (and (cl-every #'identity found) (car found))))
    ((arrow _ r) (shanks-check-find-method r name))))

(defvar shanks-check--default-ctors (make-hash-table :test 'eq :weakness 'key))

(defun shanks-check--default-ctor (entity)
  "The constructor ponyc adds to ENTITY if it has none: `new iso create()'
for a class or struct, `new create()' for a primitive or actor."
  (and (memq (shanks-entity-kind entity) '(class struct primitive actor))
       (not (cl-some (lambda (m) (or (eq (shanks-method-kind m) 'new)
                                     (eq (shanks-method-name m) 'create)))
                     (shanks-entity-method-list entity)))
       (or (gethash entity shanks-check--default-ctors)
           (puthash entity
                    (make-shanks-method :kind 'new :name 'create :entity entity
                                        :cap (and (memq (shanks-entity-kind entity) '(class struct)) 'iso)
                                        :body '(seq))
                    shanks-check--default-ctors))))

(defun shanks-check--find-in-entity (entity subst name seen)
  (unless (memq entity seen)
    (let ((m (or (cl-find name (shanks-entity-method-list entity) :key #'shanks-method-name)
                 (and (eq name 'create) (shanks-check--default-ctor entity)))))
      (if m (cons m (cons entity subst))
        (cl-loop for p in (shanks-check-provides entity)
                 for found = (shanks-case (shanks-check-subst p subst)
                               ((nom pn pargs _ _)
                                (let ((pe (shanks-check-entity pn)))
                                  (and pe (shanks-check--find-in-entity
                                           pe (shanks-check--entity-subst pe pargs)
                                           name (cons entity seen))))))
                 when found return found)))))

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

(defconst shanks-check-numeric-types
  '(U8 U16 U32 U64 U128 ULong USize I8 I16 I32 I64 I128 ILong ISize F32 F64))
(defconst shanks-check-float-types '(F32 F64))

(defun shanks-check-literal-fits (kind type)
  "Can a number literal of KIND (int or float) be given TYPE?"
  (shanks-case type
    ((unknown . _) t)
    ((nom n _ _ _)
     (or (memq n (if (eq kind 'float) shanks-check-float-types shanks-check-numeric-types))
         (let ((e (shanks-check-entity n)))
           (and e (memq (shanks-entity-kind e) '(trait interface))
                (not (null (shanks-entity-tparams e)))))))
    ((param n _ _)
     (let ((c (cdr (assq n shanks-check--tparams))))
       (or (null c) (shanks-check-literal-fits kind c))))
    ((union . ts) (cl-some (lambda (x) (shanks-check-literal-fits kind x)) ts))
    ((isect . ts) (cl-every (lambda (x) (shanks-check-literal-fits kind x)) ts))
    ((lit _) t)
    ((arrow _ r) (shanks-check-literal-fits kind r))
    (_ nil)))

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
  (shanks-case type
    ((param . _) t)
    ((arrow . _) t)
    ((nom _ args _ _) (cl-some #'shanks-check--mentions-param-p args))
    (((union isect tuple) . ts) (cl-some #'shanks-check--mentions-param-p ts))
    (_ nil)))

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
    ;; this->T is worked out for each receiver (S-This).
    ((arrow (thistype) r) (shanks-check--has-param-p r))
    ((arrow . _) t)
    ((nom _ args _ _) (cl-some #'shanks-check--has-param-p args))
    (((union isect tuple) . ts) (cl-some #'shanks-check--has-param-p ts))
    (_ nil)))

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

(defun shanks-check--constraint (name)
  (cdr (assq name shanks-check--tparams)))

(defun shanks-check--series-param (series) (nth 3 series))



(defun shanks-check--param-type-p (type) (eq (car-safe type) 'param))
(defun shanks-check--view-through (cap type) (shanks-check--view cap nil type))
(defvar shanks-check--this-cap nil
  "Inside a method's body, its receiver's capability: what `this' is in this->T.")
(defun shanks-check--this-caps ()
  "The capabilities `this' may have in this->T: the receiver's, inside a
method, and otherwise ref, val or box."
  (if shanks-check--this-cap (list shanks-check--this-cap) '(ref val box)))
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

(defun shanks-check--reified-pairs (a aeph b beph)
  "Pairs (A1 AEPH1 B1 BEPH1) of capabilities A and B may have at once,
reifying the type parameter series that viewpoint adaptation changed."
  (let ((va (shanks-check--viewed-series-p a))
        (vb (shanks-check--viewed-series-p b)))
    (if (and va vb (eq (nth 3 a) (nth 3 b)))
        (delete-dups
         (cl-loop for k in (shanks-check--series-starts a)
                  for x = (shanks-check-series-result-for a k)
                  for y = (shanks-check-series-result-for b k)
                  when (and x y) collect (list (car x) (cdr x) (car y) (cdr y))))
      (let ((as (if va (shanks-check-series-results a) (list (cons a aeph))))
            (bs (if vb (shanks-check-series-results b) (list (cons b beph)))))
        (delete-dups
         (cl-loop for x in as append
                  (cl-loop for y in bs collect (list (car x) (cdr x) (car y) (cdr y)))))))))

(defun shanks-check--arrow-cap-pairs (a b)
  "Pairs (CAP1 EPH1 CAP2 EPH2) that A and B may have at once, reifying the
type parameters' capabilities jointly, or `unreadable'."
  (let ((params nil))
    (cl-labels
        ((collect (ty)
           (pcase ty
             (`(param ,_ ,_ ,_) (let ((c (shanks-check-cap-of ty)))
                                  (when (and (shanks-check-series-p c) (not (assq (nth 3 c) params)))
                                    (push (cons (nth 3 c) c) params))))
             (`(arrow ,l ,r) (collect l) (collect r))))
         (caps (ty assign)
           ;; A list of (CAP . EPH), or `unreadable'.
           (pcase ty
             (`(nom . ,_) (list (shanks-check-cap-aliasing (shanks-check-cap-of ty) (shanks-check-eph ty))))
             (`(param . ,_)
              (let* ((c (shanks-check-cap-of ty)) (e (shanks-check-eph ty)))
                (if (and (shanks-check-series-p c) (assq (nth 3 c) assign))
                    (let ((r (shanks-check-series-result-for c (cdr (assq (nth 3 c) assign)))))
                      (if r (list (shanks-check-cap-aliasing (car r) (or e (cdr r)))) nil))
                  (shanks-check--cap-pairs c e))))
             (`(arrow ,l ,r)
              (let ((ls (caps l assign)) (rs (caps r assign)) (out nil))
                (if (or (eq ls 'unreadable) (eq rs 'unreadable)) 'unreadable
                  (catch 'unreadable
                    (dolist (lc ls)
                      (when (eq (car lc) 'tag) (throw 'unreadable 'unreadable))
                      (dolist (rc rs)
                        (shanks-case (shanks-check--view-cap-rules (car lc) (cdr lc) (car rc) (cdr rc))
                          ((:list k e) (cl-pushnew (shanks-check-cap-aliasing k e) out :test #'equal)))))
                    (nreverse out)))))
             (_ nil))))
      (collect a) (collect b)
      (let ((assigns (list nil)))
        (dolist (p params)
          (let ((starts (shanks-check--series-starts (cdr p))))
            (setq assigns (cl-loop for as in assigns append
                                   (mapcar (lambda (k) (cons (cons (car p) k) as)) starts)))))
        (catch 'done
          (let ((out nil))
            (dolist (as assigns)
              (let ((xs (caps a as)) (ys (caps b as)))
                (when (or (eq xs 'unreadable) (eq ys 'unreadable)) (throw 'done 'unreadable))
                (dolist (x xs)
                  (dolist (y ys)
                    (cl-pushnew (list (car x) (cdr x) (car y) (cdr y)) out :test #'equal)))))
            (nreverse out)))))))

(defun shanks-check--type-this-caps ()
  (if (and shanks-check--entity (eq (shanks-entity-kind shanks-check--entity) 'primitive))
      '(val) '(ref val box)))
(defun shanks-check--has-this-arrow (types) (and (cl-some #'shanks-check--this-arrow-p types) t))

(defun shanks-check--this-arrow-p (type)
  (and (eq (car-safe type) 'arrow) (equal (nth 1 type) '(thistype))))

(defvar shanks-check--matching nil
  "Non-nil while asking whether a match could succeed, where Shanks gives
a type marked \\nosupertype\\ the benefit of the doubt.")

(defun shanks-check--no-supertype-p (name)
  "Whether the type NAME is a subtype of nothing else: a struct, or a type
marked \\nosupertype\\."
  (let ((e (shanks-check-entity name)))
    (and e (not shanks-check--matching)
         (or (eq (shanks-entity-kind e) 'struct)
               (memq 'nosupertype (shanks-entity-annotations e)))
         t)))

(defun shanks-check--empty-interface-p (name)
  (let ((e (shanks-check-entity name)))
    (and e (eq (shanks-entity-kind e) 'interface)
         (null (shanks-entity-method-list e)))))

(defun shanks-check--bound-of (param constraint)
  "PARAM, a type parameter type, as its CONSTRAINT with what was done
to PARAM done to it."
  (let ((cap (nth 2 param)))
    (if (shanks-check-series-p cap)
        (shanks-check--replay-on cap (shanks-check--sets-as-series constraint (cadr param)))
      (shanks-check-with-cap constraint cap (nth 3 param)))))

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

(defun shanks-check--provided-types (type)
  "The nominal types that the nominal TYPE's entity provides, with its
type arguments in place."
  (let ((e (shanks-check-entity (nth 1 type))))
    (and e
         (cl-remove-if-not (lambda (p) (eq (car-safe p) 'nom))
                           (mapcar (lambda (p) (shanks-check-subst p (shanks-check--entity-subst e (nth 2 type))))
                                   (shanks-check-provides e))))))

(defun shanks-check--interface-p (name)
  (let ((e (shanks-check-entity name)))
    (and e (eq (shanks-entity-kind e) 'interface))))

(defun shanks-check--all-methods (type)
  "All methods of the nominal TYPE, own and inherited, as (METHOD ENTITY . SUBST)."
  (let ((e (shanks-check-entity (nth 1 type)))
        (seen nil) (result nil))
    (when e
      (cl-labels ((walk (entity subst)
                    (unless (memq entity seen)
                      (push entity seen)
                      (dolist (m (shanks-entity-method-list entity))
                        (unless (assq (shanks-method-name m) result)
                          (push (cons (shanks-method-name m) (cons m (cons entity subst))) result)))
                      (dolist (p (shanks-check-provides entity))
                        (shanks-case (shanks-check-subst p subst)
                          ((nom pn pargs _ _)
                           (let ((pe (shanks-check-entity pn)))
                             (when pe (walk pe (shanks-check--entity-subst pe pargs))))))))))
        (walk e (shanks-check--entity-subst e (nth 2 type)))))
    (mapcar #'cdr result)))

(defun shanks-check-structural-p (sub super)
  "Does SUB have every method that the interface SUPER has, compatibly?"
  (cl-every (lambda (entry) (shanks-check--has-method-rules sub entry))
            (shanks-check--all-methods super)))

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
    ('new (list 'nom (shanks-entity-name entity)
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
(defvar shanks-check--covering nil
  "Non-nil while asking whether a match's cases cover its operand.")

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
  (let ((type (shanks-check--expr-at node expect)))
    (when (and shanks-check-node-types (consp node))
      (puthash node type shanks-check-node-types)
      (puthash node shanks-check--tparams shanks-check-node-envs))
    type))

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

(defun shanks-check--structured-type-p (type)
  "Whether TYPE is one that the sendable and safe-to-write rules look
into: nominal, a type parameter, a union, intersection or tuple, or a
literal.  Others (unknown, viewpoints) are given the benefit of the doubt."
  (memq (car-safe type) '(nom param union isect tuple lit)))


;;; Locals, as inference rules
;;
;; Reading, defining and consuming locals, and the checks at the end of
;; a scope or a loop.  What Γ knows of a local v is its type, its kind
;; (let, var, param), whether it is defined and whether it is consumed
;; on the path the checker is following.

(defun shanks-check--defined-p (var) (car (shanks-check--facts var)))
(defun shanks-check--consumed-p (var) (cdr (shanks-check--facts var)))
(defun shanks-check--undefined-local (name)
  (let ((var (shanks-check--lookup name))) (and var (not (shanks-check--defined-p var)))))
(defun shanks-check--consumed-local (name)
  (let ((var (shanks-check--lookup name))) (and var (shanks-check--consumed-p var))))
(defun shanks-check--shorthand-for (name)
  (and (not (shanks-check--lookup name)) shanks-check--shorthand
       (eq name (car shanks-check--shorthand))))
(defun shanks-check--shorthand-value () (shanks-check--typeref-value (cdr shanks-check--shorthand)))
(defun shanks-check--outside-recover (var) (< (shanks-check-var-recover var) shanks-check--recover))
(defun shanks-check--tail-local (var node)
  (and node shanks-check--tails (gethash node shanks-check--tails)
       (memq (shanks-check-var-kind var) '(let var param))))
(defun shanks-check--own-field (name)
  (and shanks-check--entity (shanks-check-find-field shanks-check--entity name)))
(defun shanks-check--own-method (name)
  (and shanks-check--entity (shanks-check-find-method shanks-check--this name)))
(defun shanks-check--maybe-builtin-type (name)
  "Without the builtin package, a capitalised name may be a type in it."
  (and shanks-check--partial-world
       (let ((case-fold-search nil)) (string-match-p "\\`_?[A-Z]" (symbol-name name)))))
(defun shanks-check--declared-p (name)
  (or (shanks-check--lookup name) (shanks-check--own-field name) (shanks-check-entity name)))
(defun shanks-check--named-type (name) (list 'nom name nil))
(defun shanks-check--mark-consumed (var) (shanks-check--set-facts var t t))
(defun shanks-check--this-or-unknown () (or shanks-check--this shanks-check-unknown))
(defun shanks-check--reuses-name (name kind)
  (and (memq kind '(let var))
       (not (eq name '_))
       (let ((old (cl-loop for v in shanks-check--env
                           until (eq (shanks-check-var-kind v) 'barrier)
                           when (eq (shanks-check-var-name v) name) return v)))
         (and old (memq (shanks-check-var-kind old) '(let var param))))))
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
(defun shanks-check--at-line-of (var)
  (setq shanks-check--line (or (shanks-check-var-line var) shanks-check--line)))
(defun shanks-check--consumed-in-loop (entry before)
  "Whether ENTRY, (VAR DEFINED . CONSUMED) from the state after a loop's
body, is a local from before the loop consumed without being redefined."
  (let ((var (car entry)))
    (and (memq var (mapcar #'car before))
         (cddr entry)
         (not (cdr (shanks-check--facts-in var before))))))

(defun shanks-check--ref (name &optional node)
  (car (shanks-check--ref-rules name node)))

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

(defun shanks-check--fields-consumed-now ()
  "The field paths consumed on this path, in an assignment within the
innermost loop, and not yet given their new values: a jump out of the
loop from here leaves them consumed."
  (delete-dups
   (cl-loop for c in shanks-check--consumed-fields
            unless (memq c shanks-check--loop-fields)
            when (cddr (assq (shanks-check--path-key c) shanks-check--state))
            collect (car c))))

(defun shanks-check--fields-consumed-at-return ()
  "The field paths consumed on this path, in an assignment, and not yet
given their new values: a return from here leaves them consumed.  In a
constructor, not this object's own fields, which are checked as fields
left undefined."
  (let ((ctor (and shanks-check--method (eq (shanks-method-kind shanks-check--method) 'new))))
    (delete-dups
     (cl-loop for c in shanks-check--consumed-fields
              for path = (car c)
              when (and (cddr (assq (shanks-check--path-key c) shanks-check--state))
                        (not (and ctor (eq (car path) 'this) (= (length path) 2))))
              collect path))))

(defun shanks-check--path-name (path)
  "PATH as ponyc names it: x.f, or f for a field of this."
  (mapconcat #'symbol-name (if (eq (car path) 'this) (cdr path) path) "."))

(defun shanks-check--restore-field (e)
  "E, a field, has its new value: it is no longer consumed."
  (let ((p (shanks-check--field-path e)))
    (when p
      (dolist (c shanks-check--consumed-fields)
        (when (equal (car c) p) (shanks-check--set-facts (shanks-check--path-key c) t nil)))
      (setq shanks-check--consumed-fields
            (cl-remove-if (lambda (c) (equal (car c) p)) shanks-check--consumed-fields)))))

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

(defun shanks-check--receiver-type (r x)
  "The type of R, the receiver of a call of X."
  (let ((shanks-check--ctor-receiver (and (shanks-check--ctor-receiver-p r x) r)))
    (shanks-check-expr r nil)))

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

(defun shanks-check--lhs-consumes-field (lhs)
  "Whether LHS, an assignment's left side, consumes a var field."
  (cl-labels ((walk (n)
                (and (consp n)
                     (not (memq (car n) '(lambda object)))
                     (or (and (eq (car n) 'consume)
                              (let ((p (shanks-check--field-path (car (last n)))))
                                (and p (eq (or (shanks-check--field-kind p)
                                               (shanks-check--other-field-kind p))
                                           'var))))
                         (cl-some #'walk (shanks-check--children n))))))
    (walk lhs)))

(defun shanks-check--constraint-shape (ast)
  "What the constraint AST holds that a constraint can't, through type
aliases too: `tuple', `arrow' or nil."
  (let ((seen nil))
    (cl-labels ((walk (ty)
                  (pcase ty
                    (`(ttuple . ,_) 'tuple)
                    (`(arrow . ,_) 'arrow)
                    (`(,(or 'union 'isect) . ,ts) (cl-some #'walk ts))
                    (`(nom ,n . ,_)
                     (let ((e (shanks-check-entity n)))
                       (and e (eq (shanks-entity-kind e) 'type) (not (memq e seen))
                            (progn (push e seen) (walk (shanks-entity-alias e)))))))))
      (walk ast))))

(defun shanks-check--targets (lhs)
  "The paths that the left side LHS of an assignment assigns."
  (shanks-case lhs
    ((tuple . ts) (apply #'append (mapcar #'shanks-check--targets ts)))
    ((seq x) (shanks-check--targets x))
    (_ (let ((p (shanks-check--local-path lhs))) (and p (list p))))))

(defun shanks-check--reassigned-here (path)
  "The innermost assignment, if it assigns PATH on its left side."
  (let ((a (car shanks-check--assignments)))
    (and a (member path (shanks-check--targets (nth 0 a))) a)))

(defun shanks-check--note-field-consume (path)
  (let ((entry (cons path (shanks-check--path-root path))))
    (push entry shanks-check--consumed-fields)
    (shanks-check--set-facts (shanks-check--path-key entry) t t))
  (when shanks-check--assignments
    (push path shanks-check--assignment-consumes)))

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
    ((this) (and shanks-check--entity (shanks-entity-name shanks-check--entity)))
    ((ref y) (let ((v (shanks-check--lookup y)))
               (if v (shanks-check--entity-name-of (shanks-check-var-type v))
                 (shanks-check--field-type-name
                  (and shanks-check--entity (shanks-entity-name shanks-check--entity)) y))))
    ((typeref type) (shanks-check--entity-name-of type))
    ((dot r f _) (shanks-check--field-type-name (shanks-check--receiver-entity r) f))))

(defun shanks-check--path-owner (path)
  "The name of the entity whose field PATH's last step reads."
  (let ((owner (if (eq (car path) 'this)
                   (and shanks-check--entity (shanks-entity-name shanks-check--entity))
                 (let ((v (shanks-check--lookup (car path))))
                   (and v (shanks-check--entity-name-of (shanks-check-var-type v)))))))
    (dolist (f (butlast (cdr path)) owner)
      (setq owner (shanks-check--field-type-name owner f)))))

(defun shanks-check--ctor-p (entity-name method)
  (let* ((e (and entity-name (shanks-check-entity entity-name)))
         (m (and e (gethash method (shanks-entity-methods e)))))
    (and m (eq (shanks-method-kind m) 'new))))

(defun shanks-check--uses-field-p (node path)
  "Whether NODE, apart from consuming PATH's field, uses that field (or
a field of that name of an object of the same type): here, or in a
method that it calls, of this object or of another whose type is known,
and in the methods those call on themselves.  A constructor called on
the field uses only its type.  The symbol `abstract' if NODE calls a
method of a trait or interface, which could do anything."
  (let* ((name (car (last path)))
         (owner (shanks-check--path-owner path))
         (field-type (shanks-check--field-type-name owner name))
         (seen nil))
    (cl-labels
        ((same-owner (r self)
           (let ((o (if (consp self) (callee-receiver r (car self) (cdr self))
                      (shanks-check--receiver-entity r))))
             (or (null o) (null owner) (eq o owner))))
         (uses (n self)
           ;; SELF: the entity whose method body N is in, if not this one's.
           (cond ((not (consp n)) nil)
                 ((memq (car n) '(lambda object)) nil)
                 ((and (eq (car n) 'consume) (not self)
                       (equal (shanks-check--field-path (cadr n)) path))
                  nil)
                 ((and (eq (car n) 'ref) (eq (cadr n) name)
                       (if (consp self)
                           (and (shanks-check-find-field (car self) name)
                                (not (assq name (shanks-method-params (cdr self))))
                                (or (null owner) (eq (shanks-entity-name (car self)) owner)))
                         (and (or self (not (shanks-check--lookup name)))
                              (shanks-check--own-field name)
                              (same-owner '(this) nil))))
                  t)
                 ((and (eq (car n) 'dot) (eq (nth 2 n) name)
                       (not (eq (car-safe (nth 1 n)) 'typeref))
                       (same-owner (nth 1 n) self))
                  t)
                 ((and (eq (car n) 'call) (eq (car-safe (nth 1 n)) 'dot)
                       (not self)
                       (equal (shanks-check--field-path (nth 1 (nth 1 n))) path)
                       (shanks-check--ctor-p field-type (nth 2 (nth 1 n))))
                  ;; f.create(): only f's type.
                  (cl-some (lambda (c) (uses c self)) (cddr n)))
                 ((and (eq (car n) 'call) (callee-uses (nth 1 n) self)) t)
                 (t (cl-some (lambda (c) (uses c self))
                             (shanks-check--children n)))))
         (method-uses (entity mname)
           (let ((m (and entity (gethash mname (shanks-entity-methods entity)))))
             (when (and m (not (member (cons entity mname) seen)))
               (push (cons entity mname) seen)
               (uses (shanks-method-body m)
                     (if (eq entity shanks-check--entity) t (cons entity m))))))
         (callee-receiver (r entity method)
           ;; In ENTITY's METHOD: what R is an object of, as far as its
           ;; parameters, fields and methods say.
           (shanks-case r
             ((this) (shanks-entity-name entity))
             ((ref y) (let ((p (assq y (shanks-method-params method)))
                            (f (shanks-check-find-field entity y)))
                        (shanks-check--entity-name-of (cond (p (nth 1 p)) (f (nth 2 f))))))
             ((dot inner f _)
              (shanks-check--field-type-name (callee-receiver inner entity method) f))
             ((call f . _)
              (let* ((m (shanks-case f ((ref m) m) ((dot (this) m _) m)))
                     (callee (and m (gethash m (shanks-entity-methods entity)))))
                (and callee (shanks-check--entity-name-of (shanks-method-ret callee)))))))
         (callee-uses (f self)
           (let ((here (if (consp self) (car self) shanks-check--entity)))
             (shanks-case f
               ((ref m) (method-uses here m))
               ((dot (this) m _) (method-uses here m))
               ;; Another object's method, where its type is known here.
               ;; One of a trait or interface could do anything.
               ((dot r m _)
                (and (or (not self)
                         ;; In a method of this object's, a field of its.
                         (and (eq self t)
                              (shanks-case r
                                ((ref y) (shanks-check--own-field y))
                                ((dot (this) y _) (shanks-check--own-field y)))))
                     (cl-some (lambda (en)
                                (let ((e (shanks-check-entity en)))
                                  (when (and e (memq (shanks-entity-kind e) '(trait interface))
                                             (gethash m (shanks-entity-methods e)))
                                    (throw 'shanks-check--abstract 'abstract))
                                  (method-uses e m)))
                              (shanks-check--receiver-entities r))))))))
      (catch 'shanks-check--abstract (uses node nil)))))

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

(defun shanks-check--reassigns-parent (node path)
  "Whether an assignment in NODE (or, for a field of this object's, in a
method it calls) assigns the object that holds PATH's field, or the
local it is reached from."
  (let ((parents (cl-loop for i from 1 below (length path) collect (cl-subseq path 0 i))))
    (cl-flet ((assigns (body fields-only)
                (cl-some (lambda (a)
                           (cl-some (lambda (tgt) (and (member tgt parents) (not (equal tgt '(this)))
                                                       (or (not fields-only) (eq (car tgt) 'this))))
                                    (shanks-check--targets (nth 1 a))))
                         (shanks-check--node-paths body (lambda (n) (eq (car n) 'assign))))))
      (or (assigns node nil)
          (and (eq (car path) 'this)
               (cl-some (lambda (b) (assigns b t)) (shanks-check--called-bodies node)))))))

(defun shanks-check--errors-since (can-error) can-error)

(defun shanks-check--assign-checked (lhs rhs)
  "Check the assignment LHS = RHS, and then any fields its right side
consumes.  Whether it can raise an error (outside a try within it) is
noted on its own."
  (let* ((outer-can-error shanks-check--can-error)
         (consumes nil) (can-error nil)
         (type (let ((shanks-check--assignments (cons (list lhs rhs) shanks-check--assignments))
                     (shanks-check--assignment-consumes nil)
                     (shanks-check--consumed-fields shanks-check--consumed-fields))
                 (setq shanks-check--can-error nil)
                 (prog1 (shanks-check--assign lhs rhs)
                   (setq consumes shanks-check--assignment-consumes
                         can-error shanks-check--can-error)
                   (setq shanks-check--can-error (or outer-can-error shanks-check--can-error))))))
    (dolist (path (delete-dups (reverse consumes)))
      (shanks-check--field-consume-rules path rhs can-error))
    type))

(defun shanks-check--consumable-p (e) (memq (car-safe e) '(ref this dot)))

(defun shanks-check--consume (e)
  (car (shanks-check--consume-rules e)))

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

(defun shanks-check--facts-at-exits (states)
  "The facts holding at the end of any of STATES: one per local, the
first that has it consumed, if one does."
  (let ((result nil))
    (dolist (st states)
      (dolist (f (shanks-check--current-facts st))
        (let ((old (assq (car f) result)))
          (cond ((null old) (push f result))
                ((and (cddr f) (not (cddr old)))
                 (setq result (cons f (delq old result))))))))
    (nreverse result)))

(defun shanks-check--entry-name (entry) (shanks-check-var-name (car entry)))

(defun shanks-check--loop-consumes (before after)
  "Report variables the loop body consumes without redefining."
  (shanks-check--loop-consumes-rules before (list after)))

;;; Binding and assignment, as inference rules

(defun shanks-check--auto-recovered (expr type target)
  (shanks-check--auto-recover expr type target))
(defun shanks-check--is-jump (type) (equal type shanks-check-jump))
(defvar shanks-check-explain)

(defun shanks-check--subtype-message (message sub super)
  "MESSAGE, with the types (when `shanks-check-explain' is set)."
  (if shanks-check-explain
      (format "%s: %s is not a subtype of %s" message
              (shanks-check-type-string sub) (shanks-check-type-string super))
    message))

(defun shanks-check--bind-check (expr target message)
  "Check EXPR, whose value is bound to something of TARGET type."
  (car (shanks-check--bind-check-rules expr target message)))

(defun shanks-check--let-reassigned (var)
  "Whether assigning VAR, a let local or a parameter, would reassign it."
  (and (memq (shanks-check-var-kind var) '(let param))
       (or (shanks-check--defined-p var) (eq (shanks-check-var-kind var) 'param))))
(defun shanks-check--mark-defined (var) (shanks-check--set-facts var t nil))
(defun shanks-check--note-node-type (node type)
  (when shanks-check-node-types
    (puthash node type shanks-check-node-types)
    (puthash node shanks-check--tparams shanks-check-node-envs)))
(defun shanks-check--initial-value (name type-ast rhs declared)
  "The type of RHS, the value given a new local NAME declared (if at all)
as TYPE-AST, resolved as DECLARED.  `let x: T = x.create()' names T by x."
  (let ((shanks-check--shorthand (and type-ast (cons name type-ast))))
    (if declared
        (shanks-check--bind-check rhs declared "right side must be a subtype of left side")
      (shanks-check-expr rhs))))
(defun shanks-check--resolve-opt (type) (and type (shanks-check-resolve type)))
(defun shanks-check--update-call (lhs f args named rhs)
  "Check `a(i) = v' as `a.update(i, v)' (a(i)? = v a partial update)."
  (let ((call (list 'call (list 'dot f 'update nil) (append args (list rhs)) named)))
    (when (gethash lhs shanks-partial-marks) (puthash call t shanks-partial-marks))
    (when (gethash lhs shanks-statement-lines)
      (puthash call (gethash lhs shanks-statement-lines) shanks-statement-lines))
    (shanks-check-expr call)))
(defun shanks-check--assignable-p (lhs)
  (memq (car-safe lhs) '(let var ref dot dontcare tuple call)))
(defun shanks-check--receiver-of (recv)
  (if (equal recv '(this)) (or shanks-check--this shanks-check-unknown) (shanks-check-expr recv)))
(defun shanks-check--field-entity (type) (and (eq (car-safe type) 'nom) (shanks-check-entity (nth 1 type))))
(defun shanks-check--field-in (type name)
  (let ((e (shanks-check--field-entity type))) (and e (shanks-check-find-field e name))))
(defun shanks-check--field-type (type field)
  "FIELD's type, seen in TYPE (its type arguments put in)."
  (let ((e (shanks-check--field-entity type)))
    (shanks-check-subst (let ((shanks-check--tparams
                               (append (shanks-check--method-scope e nil) shanks-check--tparams)))
                          (shanks-check-resolve (nth 2 field) t))
                        (shanks-check--entity-subst e (nth 2 type)))))
(defun shanks-check--in-ctor (recv)
  (and (equal recv '(this)) (eq (shanks-method-kind shanks-check--method) 'new)))
(defun shanks-check--unset-field-p (ctor name) (and ctor (memq name shanks-check--unset-fields) t))
(defun shanks-check--mark-field-set (name)
  (setq shanks-check--unset-fields (remq name shanks-check--unset-fields)))
(defun shanks-check--this-p (recv) (equal recv '(this)))
(defun shanks-check--type-name (type) (nth 1 type))
(defun shanks-check--part-types (patterns type)
  "Each of PATTERNS with its part of TYPE, a tuple type (or not)."
  (cl-loop for p in patterns for i from 1
           collect (cons p (if (and (eq (car-safe type) 'tuple) (nth i type)) (nth i type)
                             shanks-check-unknown))))

(defun shanks-check--assign-field (recv name rhs)
  (car (shanks-check--assign-field-rules recv name rhs)))

(defun shanks-check--part-fits-p (part declared)
  "Whether PART, the type of a part of a tuple's value, fits a local
DECLARED for it (unknown types fit)."
  (or (shanks-check-unknown-p part) (shanks-check-unknown-p declared)
      (equal part shanks-check-jump)
      (shanks-check-subtype-p part declared)))

(defun shanks-check--pattern-local-type (decl type)
  (if decl (shanks-check-resolve decl) (shanks-check--infer-local type)))

(defun shanks-check--destructure (pattern type)
  "Define or assign the variables in the tuple PATTERN from TYPE."
  (shanks-check--destructure-rules pattern type))

(defun shanks-check--assign (lhs rhs)
  (car (shanks-check--assign-rules lhs rhs)))

;;; Calls and field reads, as inference rules
;;
;; As elsewhere, a rule decides before it acts: anything with an effect
;; on Γ (checking an expression, resolving a type, which may report an
;; error) comes after the premises that choose the rule, or before a
;; sub-judgment that then chooses on what it found.

(defun shanks-check--resolve-inferring (type)
  (let ((shanks-check--infer-targs t)) (shanks-check-resolve type)))
(defun shanks-check--constructor-of (type name)
  "The constructor NAME of TYPE, as `shanks-check-find-method' finds it."
  (let ((found (and (eq (car-safe type) 'nom) (shanks-check-find-method type name))))
    (and found (eq (shanks-method-kind (car found)) 'new) found)))
(defun shanks-check--note-target (node found)
  (when shanks-check-node-targets (puthash node found shanks-check-node-targets)))
(defun shanks-check--note-receiver (recv type)
  (when shanks-check-node-types
    (puthash recv type shanks-check-node-types)
    (puthash recv shanks-check--tparams shanks-check-node-envs)))
(defun shanks-check--type-call (node type args named)
  "Check Foo(args): Foo.create(args), or Foo.apply(args) (with Foo[T](x)
on a type that takes no type arguments being Foo.apply[T](x))."
  (let* ((e (and (eq (car-safe type) 'nom) (shanks-check-entity (cadr type))))
         (method-targs (and e (null (shanks-entity-tparams e)) (nth 2 type)))
         (type (if method-targs (list 'nom (cadr type) nil) type))
         (ttype (shanks-check--resolve-inferring type))
         (found (and (eq (car-safe ttype) 'nom) (shanks-check-find-method ttype 'create))))
    (if (and found (eq (shanks-method-kind (car found)) 'new)
             (shanks-method-params (car found)) (not method-targs))
        (shanks-check--invoke node ttype found nil args named nil)
      ;; With no parameters to create, Foo(x) is Foo.create().apply(x).
      (shanks-check--method-call node (shanks-check--typeref-value type) 'apply
                                 method-targs args named nil))))
(defun shanks-check--marked-partial (node) (gethash node shanks-partial-marks))
(defun shanks-check--maybe-error-if-marked (node)
  (when (gethash node shanks-partial-marks) (shanks-check--may-error)))
(defun shanks-check--unknown-type-p (type) (shanks-check-unknown-p type))
(defun shanks-check--field-to-apply (type name)
  "Whether NAME is a field of TYPE, a nominal type, so f(x) is f.apply(x)."
  (and (eq (car-safe type) 'nom)
       (let ((e (shanks-check-entity (nth 1 type)))) (and e (shanks-check-find-field e name)))))
(defun shanks-check--unknown-entity-p (type)
  (and (eq (car-safe type) 'nom) (null (shanks-check-entity (nth 1 type)))))
(defun shanks-check--nominal-or-param (type) (memq (car-safe type) '(nom param)))
(defun shanks-check--method-kind (method) (shanks-method-kind method))
(defun shanks-check--method-partial (method) (shanks-method-partial method))
(defun shanks-check--wanted-cap (method entity)
  (if (eq (shanks-method-kind method) 'be) 'tag (shanks-check-receiver-cap method entity)))
(defun shanks-check--may-error-if-partial (method targs rtype)
  "Note that a call of METHOD, with type arguments TARGS as written, on a
receiver of type RTYPE, may raise an error, if it is partial and not a
call of the method being checked itself: as ponyc, a body whose only
errors are from calling itself can't raise one."
  (when (and (shanks-method-partial method) (not (shanks-check--self-call-p method targs rtype)))
    (shanks-check--may-error)))

(defun shanks-check--self-call-p (method targs rtype)
  "Whether a call of METHOD with TARGS (as written) on RTYPE runs the
method being checked: METHOD is it, and it has no specialisation that
might be chosen instead.  That is so if the type arguments, the
method's and the receiver's, are its own type parameters as they are,
or if each specialisation's guard is sure to be false with them."
  (and (eq method shanks-check--method)
       (let* ((specs (and shanks-check--entity
                          (cl-remove-if-not (lambda (s) (and (not (eq s method))
                                                             (eq (shanks-method-name s) (shanks-method-name method))))
                                            (shanks-entity-specialisations shanks-check--entity))))
              (tps (shanks-method-tparams method))
              (etps (and shanks-check--entity (shanks-entity-tparams shanks-check--entity)))
              (rargs (and (eq (car-safe rtype) 'nom) (nth 2 rtype)))
              (args (mapcar (lambda (a) (ignore-errors (shanks-check-resolve a t))) targs))
              (own (lambda (names types)
                     (and (= (length names) (length types))
                          (cl-every (lambda (n ty) (equal ty (shanks-check--param-ref n))) names types)))))
         (cond ((null specs) t)
               ((and tps (null targs)) nil)
               ((and (funcall own (mapcar #'car tps) args)
                     (or (null etps) (funcall own (mapcar #'car etps) rargs)))
                t)
               (t (cl-every
                   (lambda (s)
                     (cl-some (lambda (r)
                                (let* ((i (cl-position (car r) tps :key #'car))
                                       (j (and (null i) (cl-position (car r) etps :key #'car)))
                                       (a (cond (i (nth i args)) (j (nth j rargs)))))
                                  (and a (not (shanks-check--mentions-param-p a))
                                       (not (shanks-check-subtype-p a (cdr r))))))
                              (shanks-check--guard-refinements (shanks-method-guarded s))))
                   specs))))))

(defun shanks-check--call-types (method entity subst targs)
  "(PARAMETER-TYPES . RESULT) of METHOD of ENTITY, called with SUBST for
its type's parameters and TARGS for its own."
  (let* ((mtparams (shanks-method-tparams method))
         (mtargs (mapcar (lambda (a) (shanks-check-resolve a)) targs))
         (subst (append subst
                        (cl-loop for tp in mtparams
                                 for i from 0
                                 collect (cons (car tp) (or (nth i mtargs) shanks-check-unknown)))))
         (sig (shanks-check-signature method entity nil)))
    ;; Type arguments given must be within their constraints.
    (when mtargs
      (let ((constraints (and entity
                              (mapcar #'cdr (last (let ((shanks-check--tparams nil))
                                                    (shanks-check--resolve-tparams entity method))
                                                  (length mtparams))))))
        (cl-loop for c in constraints for arg in mtargs
                 for c2 = (and c (shanks-check-subst c subst))
                 ;; A constraint still naming the caller's type parameters
                 ;; gets the benefit of the doubt.
                 when (and c arg (not (shanks-check-unknown-p c))
                           (not (shanks-check--mentions-param-p c2)))
                 do (shanks-check--constraint-rules (list arg c c2)))))
    (cons (mapcar (lambda (p) (shanks-check-subst p subst)) (car sig))
          (shanks-check-subst (cdr sig) subst))))
(defun shanks-check--parameters (method) (shanks-method-params method))
(defun shanks-check--param-slots (method ptypes args named)
  "For each parameter of METHOD: (PARAM TYPE ARG), ARG the expression
given for it, positionally or by name, or nil."
  (cl-loop for p in (shanks-method-params method)
           for ptype in ptypes
           for i from 0
           collect (list p ptype (cond ((< i (length args)) (nth i args))
                                       ((assq (car p) named) (cdr (assq (car p) named)))))))
(defun shanks-check--all-sendable (types)
  (cl-every (lambda (ty) (or (null ty) (shanks-check--sendable-rules ty))) types))
(defun shanks-check--note-sendable-args (node) (puthash node t shanks-check--sendable-args))
(defun shanks-check--names-param (name method) (assq name (shanks-method-params method)))
(defun shanks-check--call-result (kind rtype result)
  (shanks-case kind
    ;; A constructor called through a type parameter makes one of it.
    ('new (if (eq (car-safe rtype) 'param)
              (shanks-check-consume-type (shanks-check--param-ref (cadr rtype)))
            result))
    ('be (shanks-check-none))
    (_ (shanks-check--result-through rtype result))))
(defun shanks-check--unset-field-read-p (name)
  "Whether reading the field NAME of this reads it before a constructor
has given it a value (other than to call its type's constructor)."
  (and (memq name (if (shanks-check--early-this) shanks-check--unset-fields
                     shanks-check--lambda-unset))
       (not (shanks-check--lookup name))
       (not (equal shanks-check--ctor-receiver (list 'ref name)))
       (shanks-check--own-field name) t))
(defun shanks-check--sendable-params-p ()
  "Whether the method being checked must have sendable parameters: a
behaviour, an actor's constructor, or a constructor of an iso, trn or
val object (ponyc's flatten pass)."
  (let ((m shanks-check--method))
    ;; Without the builtin package, type parameters' constraints may be
    ;; unknown: give the benefit of the doubt.
    (and m (not shanks-check--partial-world)
         (pcase (shanks-method-kind m)
           ('be t)
           ('new (or (and shanks-check--entity (eq (shanks-entity-kind shanks-check--entity) 'actor))
                     (memq (shanks-method-cap m) '(iso trn val))))))))
(defun shanks-check--early-this () 
  "Whether this is a constructor that hasn't yet set every field."
  (and shanks-check--unset-fields (eq (shanks-method-kind shanks-check--method) 'new)))
(defun shanks-check--tag-callable (name)
  "Whether NAME is a method of this that a tag may call."
  (let ((found (and name shanks-check--this (shanks-check-find-method shanks-check--this name))))
    (and found
         (or (memq (shanks-method-kind (car found)) '(be new))
             (eq (shanks-check-receiver-cap (car found) (cadr found)) 'tag)))))
(defun shanks-check--tuple-index (name)
  "N if NAME is _N, a tuple element's name."
  (and (string-match "\\`_\\([0-9]+\\)\\'" (symbol-name name))
       (string-to-number (match-string 1 (symbol-name name)))))

(defun shanks-check--this-for-call (&optional name)
  "The receiver for a call of NAME on `this'."
  (car (shanks-check--this-for-call-rules name)))

(defun shanks-check--invoke (node rtype found targs args named _recv)
  "Check a call of the method FOUND, (METHOD ENTITY . SUBST), on RTYPE."
  (car (shanks-check--invoke-rules node rtype found targs args named)))

(defun shanks-check--method-call (node rtype name targs args named recv)
  ;; A call marked partial may raise an error even if we cannot tell
  ;; which method it calls.  (One that we can tell is noted when it is
  ;; invoked.)
  (unless (and (memq (car-safe rtype) '(nom param))
               (ignore-errors (shanks-check-find-method rtype name)))
    (shanks-check--maybe-error-if-marked node))
  (car (shanks-check--method-call-rules node rtype name targs args named recv)))

(defun shanks-check--call (node f args named)
  (car (shanks-check--call-rules node f args named)))

(defun shanks-check--field-of (rtype name)
  "The type of field NAME read through a reference of type RTYPE."
  (car (shanks-check--field-of-rules rtype name)))

(defun shanks-check--field-read (recv name)
  (car (shanks-check--field-read-rules recv name)))

;;; Sequences, returns, literals, operators, lambdas and captures

(defun shanks-check--statement (e)
  "The type of E, a statement whose value isn't used."
  (let ((shanks-check--value-used nil)) (shanks-check-expr e nil)))
(defun shanks-check--at-line-of-node (node)
  (setq shanks-check--line (or (shanks-check--line-of node) shanks-check--line)))

(defun shanks-check--seq (exprs expect)
  (let ((shanks-check--line shanks-check--line))
    (car (shanks-check--seq-rules exprs expect))))

(defun shanks-check--mark-tails-of (e) (when shanks-check--tails (shanks-check--mark-tails e)))
(defun shanks-check--return-value (e)
  (if e (shanks-check-expr e shanks-check--result) (shanks-check-none)))
(defun shanks-check--returns-checked ()
  "Whether a return here must give the method's result type (in a fun)."
  (and shanks-check--result (eq (shanks-method-kind shanks-check--method) 'fun)))
(defun shanks-check--result-type () shanks-check--result)

(defun shanks-check--return (e) (shanks-check--return-rules e))

(defun shanks-check--literal-type (kind expect)
  (if (eq (car expect) 'nom) expect (list 'lit kind)))

(defun shanks-check--literal (kind expect)
  (car (shanks-check--literal-rules kind expect)))

(defun shanks-check--comparison-p (op) (memq op '(== != < <= > >= ==~ !=~ <~ <=~ >~ >=~)))
(defun shanks-check--logical-p (op) (memq op '(and or xor)))
(defun shanks-check--left-expect (op expect)
  (and (not (shanks-check--comparison-p op)) (not (shanks-check--logical-p op)) expect))
(defun shanks-check--right-expect (op expect) (and (not (shanks-check--comparison-p op)) expect))
(defun shanks-check--untyped-p (type) (eq (car-safe type) 'lit))
(defun shanks-check--compared (op type) (if (shanks-check--comparison-p op) (shanks-check-bool) type))
(defvar shanks-check-operator-methods)

(defun shanks-check--operator-method (op type)
  (let ((method (cdr (assq op shanks-check-operator-methods))))
    (and method (shanks-check-find-method type method) method)))

(defun shanks-check--binop (node op a b expect)
  (car (shanks-check--binop-entry-rules node op a b expect)))

(defvar shanks-check--outer-env nil
  "While checking a lambda: the locals in scope outside it.")

(defun shanks-check--unset-capture-p (capture)
  "Whether CAPTURE, (NAME TYPE VALUE), captures a field of this that has
no value yet."
  (and (null (nth 2 capture))
       (memq (car capture) shanks-check--lambda-unset)
       (not (cl-find (car capture) shanks-check--outer-env :key #'shanks-check-var-name))
       (shanks-check--own-field (car capture)) t))

(defun shanks-check--capture-type (capture)
  "The type of a lambda's CAPTURE, (NAME TYPE VALUE)."
  (let ((outer (cl-find (car capture) shanks-check--outer-env :key #'shanks-check-var-name)))
    (cond ((nth 1 capture) (shanks-check-resolve (nth 1 capture)))
          ((nth 2 capture) (shanks-check--infer-local (shanks-check-expr (nth 2 capture))))
          (outer (shanks-check-alias (shanks-check-var-type outer)))
          (t shanks-check-unknown))))
(defun shanks-check--param-type (param)
  (if (nth 1 param) (shanks-check-resolve (nth 1 param)) shanks-check-unknown))
(defun shanks-check--lambda-body (body result)
  (let ((shanks-check--tails (make-hash-table :test 'eq)))
    (shanks-check--mark-tails body)
    (shanks-check--auto-recover (shanks-check--last-expr body)
                                (let ((shanks-check--value-used
                                       (and result (not (equal result (shanks-check-none))) t)))
                                  (shanks-check-expr body result))
                                result)))
(defun shanks-check--can-error-p () shanks-check--can-error)

(defun shanks-check--lambda-bare (node) (and (gethash node shanks-lambda-bare) t))
(defun shanks-check--lambda-receiver-cap (node) (car (gethash node shanks-caps)))
(defun shanks-check--lambda-object-cap (node) (cadr (gethash node shanks-caps)))
(defun shanks-check--lambda-partial (node) (cddr (gethash node shanks-caps)))
(defun shanks-check--lambda-tparams (node) (gethash node shanks-lambda-tparams))

(defun shanks-check--lambda (node params captures ret body)
  "Check a lambda's body, as the apply method of an object of its own.
This sets up its scope; the rules (⊢λ) check it."
  (let* ((info (gethash node shanks-caps))
         (partial (cddr info))
         (shanks-check--outer-env shanks-check--env)
         (shanks-check--lambda-unset (if (shanks-check--early-this) shanks-check--unset-fields
                                       shanks-check--lambda-unset))
         (shanks-check--env (cons (shanks-check-var-create :name nil :kind 'barrier)
                                  shanks-check--env))
         (shanks-check--state shanks-check--state)
         (shanks-check--can-error nil)
         (shanks-check--error-states nil)
         (shanks-check--exits nil)
         (shanks-check--reported-vars nil)
         (shanks-check--loop-env nil)
         (shanks-check--try-env nil)
         (shanks-check--loop nil)
         (shanks-check--breaks nil)
         (shanks-check--continues nil)
         (shanks-check--unset-fields nil)
         ;; Its body runs later, not in the assignments it is made in.
         (shanks-check--consumed-fields nil)
         (shanks-check--loop-fields nil)
         (shanks-check--tparams (append (mapcar (lambda (tp) (cons (car tp) nil))
                                                (gethash node shanks-lambda-tparams))
                                        shanks-check--tparams))
         (result (and ret (shanks-check-resolve ret)))
         (shanks-check--result result)
         (shanks-check--method (make-shanks-method :kind 'fun :name 'apply :ret ret
                                                   :partial partial
                                                   :bare (gethash node shanks-lambda-bare))))
    (shanks-check--lambda-rules params captures result body partial)
    shanks-check-unknown))

(defun shanks-check--capture-applicable (operand capture)
  (and (eq (car-safe capture) 'nom)
       (not (shanks-check--mentions-param-p capture))
       (not (shanks-check-unknown-p operand))
       (not (shanks-check--mentions-param-p operand))))
(defun shanks-check--alternatives (operand)
  (if (eq (car-safe operand) 'union) (cdr operand) (list operand)))
(defun shanks-check--nominals (types) (cl-remove-if-not (lambda (ty) (eq (car-safe ty) 'nom)) types))
(defun shanks-check--all-concrete (types) (cl-every #'shanks-check--concrete-p types))
(defun shanks-check--all-nominal (types) (cl-every (lambda (ty) (eq (car-safe ty) 'nom)) types))
(defun shanks-check--as-tag (type) (shanks-check-with-cap type 'tag))
(defun shanks-check--strict-subtype (sub super)
  (let ((shanks-check--matching t)) (shanks-check--subtype-rules sub super)))
(defun shanks-check--captured (type)
  "TYPE as a capture holds it: a second reference, unless ephemeral."
  (if (eq (shanks-check-eph type) (quote ^)) type (shanks-check-alias type)))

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
is iso^.  (ponyc reads an ephemeral iso or trn on the left as val only
in arrows it builds itself when downgrading a viewpoint, flagged
ARROW_EPH_VAL; no arrow Shanks sees is one of those.)"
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

(defun shanks-check--left-ephemeral-unique (type)
  "Whether TYPE, an arrow's left side, may be iso^ or trn^."
  (cl-some (lambda (p) (and (eq (cdr p) '^) (memq (car p) '(iso trn))))
           (if (memq (car-safe type) '(nom param))
               (shanks-check--cap-pairs (shanks-check-cap-of type) (shanks-check-eph type))
             (shanks-check--possible-caps type))))

(defun shanks-check--can-be-unique (type)
  "Whether a value of TYPE may be iso or trn."
  (cl-some (lambda (p) (memq (car p) '(iso trn))) (shanks-check--possible-caps type)))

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

(defun shanks-check--may-have-cap-p (type cap)
  "Whether a value of TYPE might be seen with capability CAP."
  (let ((pairs (shanks-check--possible-caps type)))
    (or (null pairs)
        (cl-some (lambda (p) (shanks-check--subcap-rules (car p) cap)) pairs))))

(defun shanks-check--any-type-p (type)
  "Whether TYPE is Any, which even a tuple is."
  (and (eq (car-safe type) 'nom) (eq (nth 1 type) 'Any)))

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

(defun shanks-check--plain-type-p (type)
  "Whether TYPE is a single type: not a union, intersection, tuple or arrow."
  (not (memq (car-safe type) '(union isect tuple arrow param unknown))))

(defun shanks-check--param-bound (type)
  "What type parameter TYPE might be: its constraint, or anything."
  (or (cdr (assq (nth 1 type) shanks-check--tparams)) shanks-check-unknown))
(defun shanks-check--zip (as bs) (cl-mapcar #'cons as bs))

(defun shanks-check--operand-members (type)
  "The alternatives of TYPE, a match operand: this->(A | B) is this->A
or this->B."
  (shanks-case type
    ((union . ts) (apply #'append (mapcar #'shanks-check--operand-members ts)))
    ((arrow l (union . ts))
     (shanks-check--operand-members
      (cons 'union (mapcar (lambda (x) (list 'arrow l x)) ts))))
    (_ (list type))))

(defun shanks-check--sentinel-p (type)
  "Whether TYPE is None, or a val primitive with nothing in it: matching
one against a type parameter can't give away a unique reference."
  (shanks-case type
    ((nom name _ 'val _)
     (let ((e (shanks-check-entity name)))
       (and e (eq (shanks-entity-kind e) 'primitive)
            (or (eq name 'None)
                (and (null (shanks-entity-provides e))
                     (null (shanks-entity-method-list e)))))))))

(defun shanks-check--unconstrained-param-p (type)
  "Whether TYPE is a type parameter with no constraint, not adapted."
  (shanks-case type
    ((param name cap _)
     (and (not (shanks-check--ends-in-view-p cap))
          (let ((c (assq name shanks-check--tparams))) (and c (null (cdr c))))))))

(defun shanks-check--ephemeral-arm-p (operand capture)
  "Whether OPERAND has an ephemeral alternative of CAPTURE's type parameter."
  (cl-some (lambda (m) (and (eq (car-safe m) 'param) (eq (nth 1 m) (nth 1 capture))
                            (shanks-check--ephemeral-p m)))
           (shanks-check--operand-members operand)))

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

(defun shanks-check--may-be-tag-p (type)
  (memq 'tag (mapcar #'car (shanks-check--cap-pairs (shanks-check-cap-of type)
                                                    (shanks-check-eph type)))))

(defun shanks-check--self-compat-from (operand type)
  (let ((shanks-check--match-operand operand)) (shanks-check--parts-self-compat type)))

(defun shanks-check--pairwise (pairs)
  "Matching a tuple against a tuple, element by element: the first
element that doesn't accept decides."
  (or (cl-loop for (o . p) in pairs
               for r = (shanks-check--matchtype o p)
               unless (eq r 'accept) return r)
      'accept))

(defun shanks-check--flat-union (type)
  "TYPE, a union, with the members of unions in it brought up."
  (cons 'union (cl-loop for m in (cdr type)
                        append (if (eq (car-safe m) 'union) (cdr (shanks-check--flat-union m)) (list m)))))

(defun shanks-check--unique-cap-p (type)
  (and (memq (car-safe type) '(nom param)) (memq (shanks-check-cap-of type) '(iso trn))))

(defun shanks-check--alias-compat-caps (a b)
  "Whether references with capabilities A and B can be to one object."
  (or (eq a 'tag) (eq b 'tag)
      (pcase a
        ('trn (eq b 'box))
        ('ref (memq b '(ref box)))
        ('val (memq b '(val box)))
        ('box (memq b '(trn ref val box)))
        (_ nil))))

(defun shanks-check--may-hold-top-p (type)
  "Whether a value of TYPE may be held as an empty interface."
  (shanks-case type
    (((union tuple) . ts) (cl-some #'shanks-check--may-hold-top-p ts))
    ((isect . ts) (cl-every #'shanks-check--may-hold-top-p ts))
    ((arrow _ r) (shanks-check--may-hold-top-p r))
    ((param . _) t)
    (_ (shanks-check--top-type-p type))))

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
  (shanks-case type
    (((nom param) . _) (shanks-check-with-cap type 'tag))
    (((union isect tuple)@k . ts) (cons k (mapcar #'shanks-check--erase-caps ts)))
    ((arrow _ r) (shanks-check--erase-caps r))
    (_ type)))

(defun shanks-check--union-covers-p (operand member coverer)
  "Whether every value of OPERAND that matches MEMBER also matches
COVERER, capabilities aside (as a run-time check is)."
  (or (shanks-check-subtype-p operand coverer)
      (and (not (shanks-check--mentions-param-p coverer))
           (or (shanks-check-subtype-p (shanks-check--erase-caps operand) (shanks-check--erase-caps coverer))
               (and (not (shanks-check--mentions-param-p member))
                    (or (not (memq (car-safe member) '(tuple union)))
                        (not (shanks-check--may-hold-top-p operand))
                        ;; Out of an empty interface, a tuple is matched
                        ;; element by element.
                        (shanks-check--top-type-p operand))
                    (shanks-check-subtype-p (shanks-check--erase-caps member)
                                            (shanks-check--erase-caps coverer)))))))

(defun shanks-check--matchtype (operand pattern)
  (car (shanks-check--matchtype-rules operand pattern)))

(defun shanks-check--combine-any (results)
  "An operand union's result: denied if any member is, accepted if any is."
  (cond ((memq 'deny results) 'deny) ((memq 'accept results) 'accept) (t 'reject)))
(defun shanks-check--combine-all (results)
  "An intersection's or tuple's result: denied if any part is, rejected
if any is."
  (cond ((memq 'deny results) 'deny) ((memq 'reject results) 'reject) (t 'accept)))

(defun shanks-check--union-pattern (operand pattern)
  "Matching OPERAND against the union PATTERN: each alternative of the
operand against each member; a member's denial doesn't count where
another member that it matches covers it."
  (shanks-case operand
    ((union . ms)
     (shanks-check--combine-any
      (let (rs) (cl-loop for m in ms
                         for r = (shanks-check--union-pattern m pattern)
                         do (push r rs) until (eq r 'deny))
           rs)))
    (_
     (let* ((members (cdr pattern))
            (results (mapcar (lambda (p) (shanks-check--matchtype operand p)) members))
            (ok 'reject))
       (cl-loop for p in members for r in results
                do (when (and (eq r 'deny)
                              (cl-loop for q in members for rq in results
                                       thereis (and (eq rq 'accept)
                                                    (let ((shanks-check--matching t))
                                                      (shanks-check--union-covers-p operand p q)))))
                     (setq r 'reject))
                   (when (eq r 'deny) (setq ok 'deny))
                   (when (and (eq r 'accept) (not (eq ok 'deny))) (setq ok 'accept))
                until (eq ok 'deny))
       ok))))

(defun shanks-check--nominal-match-result (operand pattern)
  "A nominal (or type parameter) OPERAND against a nominal PATTERN."
  (cond ((not (shanks-check--may-match-rules operand pattern)) 'reject)
        ((not (shanks-check--capture-safe-rules operand pattern)) 'deny)
        (t 'accept)))

(defun shanks-check--elements-vs (operand patterns)
  (mapcar (lambda (p) (shanks-check--matchtype operand p)) patterns))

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
  (pcase type
    (`(tuple . ,_) (list type))
    (`(,(or 'union 'isect) . ,ts) (apply #'append (mapcar #'shanks-check--tuple-parts ts)))
    (`(arrow ,_ ,r) (shanks-check--tuple-parts r))))

(defun shanks-check--tuple-concrete (tuple)
  (cl-every (lambda (e)
              (pcase e
                (`(tuple . ,_) (shanks-check--tuple-concrete e))
                (`(arrow ,_ ,r) (shanks-check--tuple-concrete (list 'tuple r)))
                (`(nom . ,_) (memq (shanks-entity-kind (shanks-check--provided-entity e))
                                   '(class actor primitive struct)))))
            (cdr tuple)))

(defun shanks-check--typeparam-element (type)
  (pcase type
    (`(param . ,_) t)
    (`(,(or 'union 'isect 'tuple) . ,ts) (and (cl-some #'shanks-check--typeparam-element ts) t))
    (`(arrow ,_ ,r) (shanks-check--typeparam-element r))))

(defun shanks-check--all-tag (type)
  (pcase type
    (`(,(or 'union 'isect 'tuple) . ,ts) (cons (car type) (mapcar #'shanks-check--all-tag ts)))
    (`(arrow ,_ ,r) (shanks-check--all-tag r))
    (`(,(or 'nom 'param) . ,_) (shanks-check-with-cap type 'tag))
    (_ type)))

(defun shanks-check--sub-ignoring-caps (a b)
  (shanks-check-subtype-p (shanks-check--all-tag a) (shanks-check--all-tag b)))

;;; Types written in the program, recover, and declarations, as rules

(defun shanks-check--short-of (name) (shanks-check--short-name name))
(defun shanks-check--tparam-p (name) (assq (shanks-check--short-name name) shanks-check--tparams))
(defun shanks-check--partial-world-p () shanks-check--partial-world)
(defun shanks-check--resolve-each (asts quiet) (mapcar (lambda (a) (shanks-check-resolve a quiet)) asts))
(defun shanks-check--param-as-written (ast name)
  "Type parameter NAME as AST writes it, with any capability written."
  (let* ((written (gethash ast shanks-caps)) (cap (car written)) (eph (cdr written))
         (short (shanks-check--short-name name)))
    (if cap (list 'param short cap eph)
      (shanks-check--combine-eph (list 'param short (shanks-check--param-start short) nil) eph))))
(defun shanks-check--named-entity (name) (shanks-check-entity name))
(defun shanks-check--nominal-as-written (ast name targs)
  (let* ((written (gethash ast shanks-caps)) (cap (car written)) (eph (cdr written))
         (e (shanks-check--named-entity name)))
    (if (eq (shanks-entity-kind e) 'type)
        (shanks-check--expand-alias e targs cap eph)
      (list 'nom (shanks-check--short-name name) targs (or cap (shanks-check-default-cap e)) eph))))
(defun shanks-check--with-written-cap (ast type)
  (let ((written (gethash ast shanks-caps)))
    (shanks-check--apply-cap type (car written) (cdr written))))
(defun shanks-check--viewed-through (cap-name type) (shanks-check--view-arrow (intern cap-name) type))

(defun shanks-check--required-targs (entity)
  (cl-count-if-not (lambda (tp) (nth 2 tp)) (shanks-entity-tparams entity)))
(defun shanks-check--wanted-targs (entity) (length (shanks-entity-tparams entity)))
(defun shanks-check--inferring-targs () shanks-check--infer-targs)
(defun shanks-check--constraint-pairs (entity targs)
  "For each type argument in TARGS with a constraint: (ARG CONSTRAINT
SUBSTITUTED), the constraint as written and with ENTITY's arguments in."
  (let* ((subst (shanks-check--entity-subst entity targs))
         (constraints (let ((shanks-check--tparams nil))
                        (shanks-check--resolve-tparams entity nil))))
    (cl-loop for (_name . constraint) in constraints
             for arg in targs
             when (and constraint arg)
             collect (list arg constraint (shanks-check-subst constraint subst)))))
(defun shanks-check--constraint-unchecked (arg constraint)
  "Whether ARG against CONSTRAINT is left alone: unknown, or a type
parameter, or both mention type parameters (which needs ponyc's
type-argument equivalence, not yet here)."
  (or (shanks-check-unknown-p arg) (shanks-check--has-param-p arg)
      (and (shanks-check--mentions-param-p arg) (shanks-check--mentions-param-p constraint))))
(defun shanks-check--arrow-caps (type) (shanks-check--possible-caps type))
(defun shanks-check--arrow-target (type)
  (if (eq (car-safe type) 'arrow) (shanks-check--arrow-target (nth 2 type)) type))
(defun shanks-check--mentions-param (type) (and (shanks-check--mentions-param-p type) t))

(defun shanks-check--within-constraint (arg constraint)
  (and (let ((shanks-check--constraint-mode t)) (shanks-check-subtype-p arg constraint))
       (shanks-check--constraint-cap-p arg constraint)))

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
  (car (shanks-check--resolve-rules ast quiet)))

(defun shanks-check--recover-type (type cap)
  (car (shanks-check--recover-type-rules type cap)))

(defun shanks-check--provided-entity (type)
  (and (eq (car-safe type) 'nom) (shanks-check-entity (nth 1 type))))
(defun shanks-check--entity-kind-now ()
  (and shanks-check--entity (shanks-entity-kind shanks-check--entity)))

(defun shanks-check--entity-name-now () (and shanks-check--entity (shanks-entity-name shanks-check--entity)))
(defun shanks-check--in-default-method ()
  (let ((m (or shanks-check--outer-method shanks-check--method)))
    (and shanks-check--entity m (memq (shanks-method-kind m) '(fun be))
         (memq (shanks-entity-kind shanks-check--entity) '(trait interface)) t)))
(defun shanks-check--method-noalloc (m) (and (memq 'noalloc (shanks-method-annotations m)) t))
(defun shanks-check--dontcares (p)
  (cond ((eq p '_) (list p))
        ((consp p) (apply #'append (mapcar #'shanks-check--dontcares p)))))

(defun shanks-check--provided-methods (type)
  "Each (NAME KIND) of a method, default or specialisation, that a type
providing TYPE gets from it and from what it provides, each name and
kind once; not a method with no specialisations that the type being
checked defines itself, which replaces it."
  (let ((result nil) (seen nil) (grouped nil))
    (cl-labels ((walk (ty)
                  (let ((e (shanks-check--provided-entity ty)))
                    (when (and e (not (memq e seen)))
                      (push e seen)
                      (dolist (m (shanks-entity-specialisations e))
                        (cl-pushnew (shanks-method-name m) grouped))
                      (dolist (m (append (shanks-entity-method-list e)
                                         (shanks-entity-specialisations e)))
                        (cl-pushnew (list (shanks-method-name m) (shanks-method-kind m)
                                          (and (memq 'noalloc (shanks-method-annotations m)) t))
                                    result :test #'equal))
                      (dolist (p (shanks-entity-provides e))
                        (let ((r (ignore-errors (shanks-check-resolve p t))))
                          (dolist (x (if (eq (car-safe r) 'isect) (cdr r) (list r)))
                            (walk x))))))))
      (walk type))
    (let ((own (and shanks-check--entity
                    (mapcar #'shanks-method-name (shanks-entity-method-list shanks-check--entity)))))
      (cl-remove-if (lambda (m) (and (memq (car m) own) (not (memq (car m) grouped))))
                    (nreverse result)))))

(defun shanks-check--trait-or-interface (type)
  (memq (shanks-entity-kind (shanks-check--provided-entity type)) '(trait interface)))

(defun shanks-check--current-env () shanks-check--env)
(defun shanks-check--unset-fields-now () shanks-check--unset-fields)
(defun shanks-check--method-body (body kind result)
  "The type of a method's BODY, of KIND, with RESULT type."
  (let ((shanks-check--tails (make-hash-table :test 'eq)))
    (when (eq kind 'fun) (shanks-check--mark-tails body))
    (shanks-check--auto-recover (shanks-check--last-expr body)
                                (let ((shanks-check--value-used
                                       ;; A fun with no result type written gives None.
                                       (and (eq kind 'fun) result
                                            (not (equal result (shanks-check-none))))))
                                  (shanks-check-expr body result))
                                result)))

(defun shanks-check--scope-end (type outer)
  "End the scope begun at OUTER, after an expression of TYPE (⊢ᴱ)."
  (let ((shanks-check--line shanks-check--line))
    (shanks-check--body-end-rules type outer))
  type)

(defun shanks-check--note-exit (target)
  "Note a jump from here to where Γ's locals are TARGET."
  (push (list shanks-check--state shanks-check--env target) shanks-check--exits))
(defun shanks-check--try-env-now () shanks-check--try-env)
(defun shanks-check--unreported (vars)
  (cl-remove-if (lambda (v) (memq v shanks-check--reported-vars)) vars))
(defun shanks-check--note-reported (vars)
  (setq shanks-check--reported-vars (append vars shanks-check--reported-vars)))
(defun shanks-check--uninit-var-p (var)
  "Whether VAR is a `var' declared without a value."
  (and (eq (shanks-check-var-kind var) 'var)
       (let ((oldest nil))
         (dolist (f shanks-check--state) (when (eq (car f) var) (setq oldest f)))
         (and oldest (not (cadr oldest))))))
(defun shanks-check--uninit-vars-since (outer)
  (cl-remove-if-not #'shanks-check--uninit-var-p (shanks-check--declared-since outer)))
(defun shanks-check--set-on-jumps (var)
  "Whether VAR has a value on every jump noted that leaves its scope."
  (cl-every (lambda (exit)
              (or (not (memq var (nth 1 exit)))
                  (memq var (nth 2 exit))
                  (car (shanks-check--facts-in var (nth 0 exit)))))
            shanks-check--exits))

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

(defun shanks-check--snapshot ()
  "Γ as it is: (ENV STATE UNSET-FIELDS)."
  (list shanks-check--env shanks-check--state shanks-check--unset-fields))
(defun shanks-check--restore (snapshot)
  (setq shanks-check--env (nth 0 snapshot)
        shanks-check--state (nth 1 snapshot)
        shanks-check--unset-fields (nth 2 snapshot)))
(defun shanks-check--env-of (snapshot) (nth 0 snapshot))
(defun shanks-check--fall-through (snapshot)
  "Γ for the next case of a match, from SNAPSHOT, Γ before this case: this
case's pattern may not match, or its guard may be false, so what its
pattern and guard did to the locals of SNAPSHOT may have happened."
  (let* ((before (nth 1 snapshot))
         (now (cl-remove-if-not (lambda (entry) (assq (car entry) before)) shanks-check--state)))
    (if (equal now before) snapshot
      (list (nth 0 snapshot) (shanks-check--merge-states (list before now)) (nth 2 snapshot)))))
(defun shanks-check--env-now () shanks-check--env)
(defun shanks-check--set-env (env) (setq shanks-check--env env))
(defun shanks-check--outcome (type)
  "Where a branch of TYPE ends: (TYPE STATE UNSET-FIELDS)."
  (list type shanks-check--state shanks-check--unset-fields))
(defun shanks-check--outcome-state (outcome) (nth 1 outcome))
(defun shanks-check--live-outcomes (outcomes)
  "The OUTCOMES whose facts count: those that say so, or that finish."
  (cl-remove-if-not (lambda (b) (if (> (length b) 3) (nth 3 b)
                                  (not (equal (car b) shanks-check-jump))))
                    outcomes))
(defun shanks-check--union-of (outcomes) (apply #'shanks-check-union (mapcar #'car outcomes)))
(defun shanks-check--set-state (state) (setq shanks-check--state state))
(defun shanks-check--state-now () shanks-check--state)
(defun shanks-check--set-unset (fields) (setq shanks-check--unset-fields fields))
(defun shanks-check--unset-union (outcomes)
  (delete-dups (apply #'append (mapcar #'caddr outcomes))))
(defun shanks-check--locals-of (states)
  (delete-dups (apply #'append (mapcar (lambda (st) (mapcar #'car st)) states))))
(defun shanks-check--facts-of (var states)
  "VAR's facts, (DEFINED . CONSUMED), in each of STATES."
  (mapcar (lambda (st) (or (cdr (assq var st)) (cons t nil))) states))
(defun shanks-check--states-of (outcomes) (mapcar #'cadr outcomes))
(defun shanks-check--single-p (list) (and list (null (cdr list))))

(defun shanks-check--condition-reached (type)
  "Whether a repeat's condition is reached after a body of TYPE."
  (or (not (equal type shanks-check-jump)) shanks-check--continues))

(defun shanks-check--guard-scope (guard)
  "Bring GUARD's refinements of type parameters into scope; return the
type parameters as they were."
  (prog1 shanks-check--tparams
    (setq shanks-check--tparams (append (shanks-check--guard-refinements guard)
                                        shanks-check--tparams))))
(defun shanks-check--set-tparams (tparams) (setq shanks-check--tparams tparams))
(defun shanks-check--enter-loop ()
  "Start a loop's body or condition: return what to restore after."
  (prog1 (list shanks-check--loop shanks-check--breaks shanks-check--continues shanks-check--absorbed
               shanks-check--loop-env shanks-check--loop-fields shanks-check--loop-value-used)
    (setq shanks-check--loop t shanks-check--breaks nil shanks-check--continues nil
          shanks-check--absorbed nil shanks-check--loop-env shanks-check--env
          shanks-check--loop-fields shanks-check--consumed-fields
          shanks-check--loop-value-used shanks-check--this-value-used)))
(defun shanks-check--leave-loop (saved)
  "End what `shanks-check--enter-loop' began; return its exits,
(BREAKS . CONTINUES)."
  (prog1 (cons shanks-check--breaks shanks-check--continues)
    (setq shanks-check--loop (nth 0 saved) shanks-check--breaks (nth 1 saved)
          shanks-check--continues (nth 2 saved) shanks-check--absorbed (nth 3 saved)
          shanks-check--loop-env (nth 4 saved) shanks-check--loop-fields (nth 5 saved)
          shanks-check--loop-value-used (nth 6 saved))))
(defun shanks-check--take-absorbed ()
  (mapcar (lambda (st) (list st nil nil)) shanks-check--absorbed))
(defun shanks-check--since (list mark)
  "The entries of LIST, newest first, noted since it had MARK entries."
  (cl-subseq list 0 (max 0 (- (length list) mark))))
(defun shanks-check--before (list mark)
  "LIST as it was when it had MARK entries."
  (nthcdr (max 0 (- (length list) mark)) list))
(defun shanks-check--absorb-exits (marks)
  "Set aside the breaks and continues noted since MARKS (as
`shanks-check--exits-now' gives): they are in code never reached."
  (dolist (b (reverse (shanks-check--since shanks-check--breaks (nth 0 marks))))
    (push (car b) shanks-check--absorbed))
  (dolist (c (reverse (shanks-check--since shanks-check--continues (nth 1 marks))))
    (push (car c) shanks-check--absorbed))
  (setq shanks-check--breaks (shanks-check--before shanks-check--breaks (nth 0 marks))
        shanks-check--continues (shanks-check--before shanks-check--continues (nth 1 marks)))
  (shanks-check--drop-exits marks))
(defun shanks-check--drop-exits (marks)
  "Forget the jumps out of scopes, and the errors, noted since MARKS:
they are never taken."
  (setq shanks-check--exits (shanks-check--before shanks-check--exits (nth 3 marks))
        shanks-check--error-states (shanks-check--before shanks-check--error-states (nth 2 marks))))
(defun shanks-check--valued-breaks (breaks) (cl-remove-if-not #'cadr breaks))
(defun shanks-check--valueless-breaks (breaks)
  "Where BREAKS without a value go: to the else clause, as
(STATE . UNSET-FIELDS)."
  (mapcar (lambda (br) (cons (car br) (nth 2 br))) (cl-remove-if #'cadr breaks)))
(defun shanks-check--enter-else (points &optional with-now)
  "Start an else clause reached from POINTS, each (STATE . UNSET-FIELDS),
and WITH-NOW, from Γ as it is too: return what to restore after."
  (prog1 (cons shanks-check--state shanks-check--unset-fields)
    (let ((points (if with-now (cons (cons shanks-check--state shanks-check--unset-fields) points)
                    points)))
      (when points
        (setq shanks-check--state (shanks-check--merge-states (mapcar #'car points))
              shanks-check--unset-fields (delete-dups (apply #'append (mapcar #'cdr points))))))))
(defun shanks-check--leave-else (saved)
  (setq shanks-check--state (car saved) shanks-check--unset-fields (cdr saved)))
(defun shanks-check--enter-for ()
  (prog1 (list shanks-check--loop shanks-check--continues shanks-check--loop-env
               shanks-check--loop-value-used)
    (setq shanks-check--loop t shanks-check--continues nil shanks-check--loop-env shanks-check--env
          shanks-check--loop-value-used shanks-check--this-value-used)))
(defun shanks-check--leave-for (saved)
  (setq shanks-check--loop (nth 0 saved) shanks-check--continues (nth 1 saved)
        shanks-check--loop-env (nth 2 saved) shanks-check--loop-value-used (nth 3 saved)))
(defun shanks-check--note-continue ()
  (shanks-check--note-exit shanks-check--loop-env)
  (push (cons shanks-check--state shanks-check--unset-fields) shanks-check--continues))
(defun shanks-check--loop-start (before after-cond)
  "Where a while loop's body starts, for what it must give back: the
locals with a value before the condition (which runs again) or after."
  (append (cl-remove-if-not (lambda (f) (and (cadr f) (not (cddr f))))
                            (shanks-check--current-facts before))
          after-cond))
(defun shanks-check--loop-exits (body breaks continues)
  "The flow states where a loop's body ends: after BODY's outcome, if it
finishes, and at its BREAKS and CONTINUES."
  (append (and body (not (equal (car body) shanks-check-jump)) (list (cadr body)))
          (mapcar #'car breaks) (mapcar #'car continues)))
(defun shanks-check--break-exits (breaks)
  "The outcomes of a loop's BREAKS, each (STATE TYPE UNSET-FIELDS): they
count."
  (mapcar (lambda (br) (list (nth 1 br) (nth 0 br) (nth 2 br) t)) breaks))
(defun shanks-check--without-facts (outcome)
  "OUTCOME, with the facts of Γ as it is now."
  (list (car outcome) shanks-check--state (cl-caddr outcome)))
(defun shanks-check--save-can-error ()
  "Start a try's body: return what to restore after it."
  (prog1 (cl-list* shanks-check--can-error shanks-check--try-env shanks-check--error-states)
    (setq shanks-check--can-error nil shanks-check--error-states nil
          shanks-check--try-env shanks-check--env)))
(defun shanks-check--set-can-error (saved)
  "End a try's body begun by `shanks-check--save-can-error': return the
flow states where it may raise an error."
  (prog1 shanks-check--error-states
    (setq shanks-check--can-error (car saved) shanks-check--try-env (cadr saved)
          shanks-check--error-states (cddr saved))))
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

(defun shanks-check--then-end (at-end start)
  "End a try's then clause begun at START (`shanks-check--then-start'),
going on from the try's end, AT-END: with what the clause did."
  (let ((changed
         (cl-loop for f in (shanks-check--current-facts shanks-check--state)
                  for old = (assq (car f) start)
                  unless (equal f old)
                  collect (let ((was (or (assq (car f) at-end) old)))
                            ;; What changed, over what held at the end.
                            (cl-list* (car f)
                                      (if (eq (cadr f) (cadr old)) (cadr was) (cadr f))
                                      (if (eq (cddr f) (cddr old)) (cddr was) (cddr f)))))))
    (setq shanks-check--state (append changed at-end))))

(defun shanks-check--define-on-exits (marks before)
  "Mark the locals defined since BEFORE as defined on the breaks,
continues and errors noted since MARKS, from `shanks-check--exits-now'."
  (let ((defined (cl-loop for f in (shanks-check--current-facts shanks-check--state)
                          when (and (cadr f) (not (car (shanks-check--facts-in (car f) before))))
                          collect (car f))))
    (when defined
      (cl-labels ((patch (state)
                    (dolist (v defined state)
                      (push (cons v (cons t (cdr (shanks-check--facts-in v state)))) state)))
                  (patch-head (entry) (cons (patch (car entry)) (cdr entry)))
                  ;; LIST with each entry noted since MARK changed by F.
                  (update (list mark f)
                    (let ((n (max 0 (- (length list) mark))))
                      (append (mapcar f (cl-subseq list 0 n)) (nthcdr n list)))))
        (setq shanks-check--breaks (update shanks-check--breaks (nth 0 marks) #'patch-head)
              shanks-check--continues (update shanks-check--continues (nth 1 marks) #'patch-head)
              shanks-check--error-states (update shanks-check--error-states (nth 2 marks) #'patch)
              shanks-check--exits (update shanks-check--exits (nth 3 marks) #'patch-head))))))

(defun shanks-check--error-start (states)
  "The flow facts a try's else clause starts with, after an error raised
in one of STATES.  With none, the else clause is never reached: every
local is taken to be defined there, so that it reports nothing."
  (if states (shanks-check--merge-states states)
    (append (mapcar (lambda (f) (cons (car f) (cons t nil)))
                    (shanks-check--current-facts shanks-check--state))
            shanks-check--state)))

(defun shanks-check--merge-states (states)
  "The flow facts where STATES meet (as ⊔ˢ), or Γ's own, if none."
  (cond ((null states) shanks-check--state)
        ((null (cdr states)) (car states))
        (t (car (shanks-check--merge-rules (shanks-check--locals-of states) states
                                           shanks-check--state)))))
(defun shanks-check--enter-recover () (setq shanks-check--recover (1+ shanks-check--recover)))
(defun shanks-check--leave-recover () (setq shanks-check--recover (1- shanks-check--recover)))
(defun shanks-check--trusted (type)
  (if (equal type shanks-check-jump) type shanks-check-unknown))
(defun shanks-check--array-element (type expect)
  "The element type of an array literal: TYPE as written, or what
EXPECT says, unless that is a type parameter."
  (or (and type (shanks-check-resolve type))
      (let ((e (shanks-check--array-element-type expect)))
        (and e (not (eq (car-safe e) 'param)) e))))
(defun shanks-check--array-of (etype types)
  "Array[ETYPE] ref^, or of what TYPES are if no ETYPE is known."
  (if (shanks-check-entity 'Array)
      (list 'nom 'Array (list (or etype
                                  (let ((u (apply #'shanks-check-union
                                                  (mapcar #'shanks-check--infer-local types))))
                                    (if (equal u shanks-check-jump) shanks-check-unknown u))))
            'ref '^)
    shanks-check-unknown))
(defun shanks-check--mark-sendable-args (node) (puthash node t shanks-check--sendable-args))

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

(defun shanks-check--report (message judge &optional context)
  "Report MESSAGE as an error from a rule's `expect' premise: JUDGE asks
the premise again, and CONTEXT says which it was (see
`shanks-rules-format-explanation')."
  (shanks-check-error "%s" message)
  (shanks-check--explain-error judge context))

(defun shanks-check--unknown-type () shanks-check-unknown)
(defun shanks-check--jump-type () shanks-check-jump)
(defun shanks-check--value-used () shanks-check--this-value-used)
(defun shanks-check--in-loop () shanks-check--loop)
(defun shanks-check--written-cap (node) (car (gethash node shanks-caps)))
(defun shanks-check--intrinsic-p (node) (gethash node shanks-intrinsics))
(defun shanks-check--string-type ()
  (if (shanks-check-entity 'String) '(nom String nil val nil) shanks-check-unknown))
(defun shanks-check--usize-type ()
  (if (shanks-check-entity 'USize) '(nom USize nil val nil) shanks-check-unknown))
(defun shanks-check--declared-type (type)
  (or (and type (shanks-check-resolve type)) shanks-check-unknown))
(defun shanks-check--consumed-as (type cap) (list 'nom (nth 1 type) (nth 2 type) cap '^))
(defun shanks-check--note-break (type)
  (shanks-check--note-exit shanks-check--loop-env)
  (push (list shanks-check--state type shanks-check--unset-fields) shanks-check--breaks))
(defun shanks-check--throw-intrinsic () (throw 'shanks-check-intrinsic nil))

(defun shanks-check--tuple-types (elems expect)
  "The types of a tuple's ELEMS, each checked against its part of EXPECT."
  (cl-loop for e in elems
           for i from 0
           collect (shanks-check-expr e (and (eq (car-safe expect) 'tuple) (nth (1+ i) expect)))))

(defun shanks-check--unop-result (node op type operand)
  "The type of OP applied to OPERAND, of TYPE: on anything but a
literal, - and `not' are calls of methods (neg, op_not)."
  (let ((method (shanks-case op ('- 'neg) ('-~ 'neg_unsafe) ('not 'op_not))))
    (if (and method (memq (car-safe type) '(nom param))
             (shanks-check-find-method type method))
        (shanks-check--method-call node type method nil nil nil operand)
      type)))

(defun shanks-check--as-result (type-ast target)
  "The type `x as T' gives, T resolved as TARGET: `x as (_, T)' gives
only the parts not written `_'."
  (if (and (eq (car-safe type-ast) 'ttuple) (member '(nom _ nil) (cdr type-ast)))
      (let ((kept (cl-loop for ast in (cdr type-ast) for ty in (cdr target)
                           unless (equal ast '(nom _ nil)) collect ty)))
        (if (cdr kept) (cons 'tuple kept) (car kept)))
    target))

(defun shanks-check--object-fields (entity)
  "Check an object literal's field initialisers.  They run when the
object is made, in a scope of their own that knows the fields already
initialised.  What it provides is checked as a type's is."
  (let ((shanks-check--entity entity))
    (dolist (p (shanks-entity-provides entity))
      (shanks-check--provides-rules (shanks-check-resolve p t))))
  (let ((shanks-check--env (cons (shanks-check-var-create :name nil :kind 'barrier)
                                 shanks-check--env)))
    (dolist (f (shanks-entity-fields entity))
      (let ((ftype (shanks-check-resolve (nth 2 f) t)))
        (when (nth 3 f)
          (let ((outer shanks-check--env))
            (shanks-check--scope-end (shanks-check-expr (nth 3 f) ftype) outer)))
        (shanks-check--define (nth 1 f) ftype (if (eq (car f) 'var) 'var 'let) t)))))

(defun shanks-check--expr-judged (node expect)
  "NODE's type, as the ⊢ judgment's premises want it: a list of it."
  (list (shanks-check-expr node expect)))

(defun shanks-check--expr (node expect)
  (car (shanks-check--expr-rules node expect)))

(defun shanks-check--may-error ()
  (setq shanks-check--can-error t)
  (cl-incf shanks-check--error-count)
  (push shanks-check--state shanks-check--error-states))

(defun shanks-check--this-expr ()
  (if (and shanks-check--unset-fields
           (eq (shanks-method-kind shanks-check--method) 'new))
      ;; Before every field is set, `this' is only a tag.
      (shanks-check-with-cap (or shanks-check--this shanks-check-unknown) 'tag)
    (or shanks-check--this shanks-check-unknown)))


(defun shanks-check--mark-tails (node)
  "Record the nodes in result position in NODE in `shanks-check--tails'."
  (when (consp node)
    (puthash node t shanks-check--tails)
    (shanks-case node
      ((seq . es) (shanks-check--mark-tails (car (last es))))
      ((if clauses else)
       (dolist (c clauses) (shanks-check--mark-tails (cdr c)))
       (shanks-check--mark-tails else))
      ((ifdef _ then else) (shanks-check--mark-tails then) (shanks-check--mark-tails else))
      ((iftype clauses else)
       (dolist (c clauses) (shanks-check--mark-tails (car (last c))))
       (shanks-check--mark-tails else))
      ((match _ cases else)
       (dolist (c cases) (shanks-check--mark-tails (nth 2 c)))
       (shanks-check--mark-tails else))
      ((try body else _) (shanks-check--mark-tails body) (shanks-check--mark-tails else))
      ((recover body) (shanks-check--mark-tails body))
      ((tuple . es) (mapc #'shanks-check--mark-tails es))
      ((return e) (shanks-check--mark-tails e)))))



(defun shanks-check--typeref-value (type-ast)
  "The value of a type used as an expression: Foo is Foo.create()."
  (let ((type (let ((shanks-check--infer-targs t)) (shanks-check-resolve type-ast))))
    (shanks-case type
      ((nom n _ _ _)
       (let* ((e (shanks-check-entity n))
              (ctor (and e (or (cl-find 'create (shanks-entity-method-list e) :key #'shanks-method-name)
                               (shanks-check--default-ctor e)))))
         (cond
          ((and ctor (eq (shanks-method-kind ctor) 'new))
           (shanks-check-subst (shanks-check-result-type ctor e)
                               (shanks-check--entity-subst e (nth 2 type))))
          (t (shanks-check-with-eph type '^)))))
      (_ shanks-check-unknown))))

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

(defun shanks-check--like-this (name)
  "Whether NAME differs from `this' only by case."
  (and name (symbolp name) (not (eq name 'this))
       (string= (downcase (symbol-name name)) "this")))

(defun shanks-check--method-permission (kind entity part)
  (let ((row (cl-find-if (lambda (r) (and (eq (nth 0 r) kind) (eq (nth 1 r) entity)))
                         shanks-check-method-permissions)))
    (and row (nth (cl-position part '(kind entity cap bare return error body)) row))))

(defun shanks-check--method-has (method part)
  (pcase part
    ('cap (and (shanks-method-cap method) t))
    ('bare (and (shanks-method-bare method) t))
    ('return (and (shanks-method-ret method) t))
    ('error (and (shanks-method-partial method) t))
    ('body (and (shanks-method-body method) t))))

(defun shanks-check--alias-entity (name)
  (let ((e (and (symbolp name) (not (assq (shanks-check--short-name name) shanks-check--tparams))
                (ignore-errors (shanks-check-entity name)))))
    (and e (eq (shanks-entity-kind e) 'type) t)))
(defun shanks-check--alias-cap-param (name)
  (let* ((e (shanks-check-entity name))
         (names (mapcar #'car (shanks-entity-tparams e))))
    (cl-labels ((walk (ty)
                  (pcase ty
                    (`(nom ,n nil) (and (memq n names) n))
                    (`(nom ,n ,_) (and (memq n names) n))
                    (`(,(or 'union 'isect) . ,ts) (cl-some #'walk ts))
                    (`(arrow ,_ ,r) (walk r)))))
      (walk (shanks-entity-alias e)))))
(defun shanks-check--converted-param (type)
  (pcase type
    (`(param ,n ,c ,_) (and c (or (not (shanks-check-series-p c)) (assq 'convert (nth 2 c))) n))
    ((pred consp) (cl-some #'shanks-check--converted-param (cdr type)))))

(defun shanks-check--init-lookup (type name)
  (and (eq name '_init) (shanks-check--init-lookup-1 type)))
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

(defun shanks-check--dot-root (e)
  (while (eq (car-safe e) 'dot) (setq e (nth 1 e)))
  e)
(defun shanks-check--tparam-in-scope (name) (and (assq name shanks-check--tparams) t))
(defun shanks-check--repeated-name (types)
  (let ((seen nil) (found nil))
    (dolist (ty types found)
      (when (and (not found) (eq (car-safe ty) 'nom))
        (if (memq (nth 1 ty) seen) (setq found (nth 1 ty)) (push (nth 1 ty) seen))))))
(defun shanks-check--guard-leaves (g)
  (if (memq (car-safe g) '(and or))
      (append (shanks-check--guard-leaves (nth 1 g)) (shanks-check--guard-leaves (nth 2 g)))
    (list g)))
(defun shanks-check--final-return (method)
  (let ((e (shanks-method-body method)) (in-with nil))
    (while (memq (car-safe e) '(seq with))
      (when (eq (car e) 'with) (setq in-with t))
      (setq e (car (last e))))
    (and (eq (car-safe e) 'return) (if in-with 'with 'method))))
(defun shanks-check--method-guard (method) (shanks-method-guarded method))

(defun shanks-check--private-name (name)
  (and name (symbolp name) (string-prefix-p "_" (symbol-name name))))

(defvar shanks-check--this-context nil
  "bare in a bare method's body, default in a default argument, else nil.")
(defun shanks-check--this-context () shanks-check--this-context)
(defun shanks-check--set-this-context (c) (setq shanks-check--this-context c) nil)
(defun shanks-check--var-kind (v) (shanks-check-var-kind v))

(defvar shanks-check--outer-method nil
  "The method being checked, not a lambda's apply method in it.")
(defun shanks-check--method-param-p (name)
  (let ((m (or shanks-check--outer-method shanks-check--method)))
    (and m (assq name (shanks-method-params m)) t)))
(defun shanks-check--in-lambda () (and shanks-check--outer-env t))

(defun shanks-check--in-bare-method ()
  (and shanks-check--method (shanks-method-bare shanks-check--method) t))

(defun shanks-check--this-viewpoint-p (method)
  "Whether METHOD's signature or its locals' declared types use this->."
  (cl-labels ((in-type (ty) (cond ((equal ty '(thistype)) t)
                                  ((consp ty) (or (in-type (car ty)) (in-type (cdr ty))))))
              (in-body (e)
                (pcase e
                  (`(,(or 'lambda 'object) . ,_) nil)
                  (`(,(or 'let 'var) ,_ ,ty) (in-type ty))
                  ((pred consp) (cl-some #'in-body (cl-remove-if-not #'consp e))))))
    (or (cl-some (lambda (p) (in-type (nth 1 p))) (shanks-method-params method))
        (in-type (shanks-method-ret method))
        (in-body (shanks-method-body method)))))

(defun shanks-check--method-returns-none (method)
  (let ((ret (shanks-method-ret method)))
    (or (null ret)
        (let ((ty (ignore-errors (shanks-check-resolve ret t))))
          (and (eq (car-safe ty) 'nom) (eq (nth 1 ty) 'None))))))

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

(defun shanks-check--address-partial (rtype name)
  "Whether the method NAME that addressof takes on RTYPE is partial."
  (shanks-case rtype
    ((union . ts) (cl-some (lambda (ty) (shanks-check--address-partial ty name)) ts))
    ((isect . ts)
     (let ((having (cl-remove-if-not (lambda (ty) (ignore-errors (shanks-check-find-method ty name))) ts)))
       (and having (cl-every (lambda (ty) (shanks-check--address-partial ty name)) having))))
    ((arrow _ r) (shanks-check--address-partial r name))
    ((param n . _) (let ((c (cdr (assq n shanks-check--tparams))))
                     (if (and c (not (eq (car-safe c) 'param)))
                         (shanks-check--address-partial c name)
                       (let ((found (ignore-errors (shanks-check-find-method rtype name))))
                         (and found (shanks-method-partial (car found)))))))
    (_ (let* ((found (ignore-errors (shanks-check-find-method rtype name)))
              (m (car found)) (en (cadr found)))
         (and m
              (let* ((etps (and en (shanks-entity-tparams en)))
                     (rargs (and (eq (car-safe rtype) 'nom) (nth 2 rtype)))
                     (chosen (and en etps
                                  (cl-find-if
                                   (lambda (s)
                                     (and (eq (shanks-method-name s) name)
                                          (let ((refs (let ((shanks-check--tparams
                                                             (append (mapcar (lambda (tp) (cons (car tp) nil)) etps)
                                                                     shanks-check--tparams)))
                                                        (shanks-check--guard-refinements (shanks-method-guarded s)))))
                                            (and refs
                                                 (cl-every (lambda (r)
                                                             (let* ((j (cl-position (car r) etps :key #'car))
                                                                    (a (and j (nth j rargs))))
                                                               (and a (not (shanks-check--mentions-param-p a))
                                                                    (shanks-check-subtype-p a (cdr r)))))
                                                           refs)))))
                                   (shanks-entity-specialisations en)))))
                (shanks-method-partial (or chosen m))))))))

(defun shanks-check--case-clashes (type)
  "For each method that the entity being checked would get from TYPE,
whose name differs only in case from one of its own fields or methods:
(NAME . OTHER)."
  (let* ((e shanks-check--entity)
         (p (and (eq (car-safe type) 'nom) (shanks-check-entity (nth 1 type))))
         (own (and e (append (mapcar #'cadr (shanks-entity-fields e))
                             (mapcar #'shanks-method-name (shanks-entity-method-list e)))))
         (result nil))
    (when (and e p)
      (dolist (m (shanks-entity-method-list p))
        (let ((n (shanks-method-name m)))
          (unless (memq n own)
            (let ((clash (cl-find-if (lambda (o) (and (not (eq o n))
                                                      (string= (downcase (symbol-name o))
                                                               (downcase (symbol-name n)))))
                                     own)))
              (when (and clash (not (assq n result)))
                (push (cons n clash) result)))))))
    (nreverse result)))

(defun shanks-check--in-noalloc ()
  (and shanks-check--method (memq 'noalloc (shanks-method-annotations shanks-check--method)) t))

(defun shanks-check--reachable-methods (method entity targs)
  "The methods that a call of METHOD of ENTITY with TARGS (as written) may
run: a specialisation whose guard is sure to hold with them instead of
the default; otherwise the default and each specialisation whose guard
may hold."
  (let* ((name (shanks-method-name method))
         (specs (and entity (cl-remove-if-not (lambda (s) (and (not (eq s method)) (eq (shanks-method-name s) name)))
                                              (shanks-entity-specialisations entity))))
         (tps (shanks-method-tparams method))
         (args (mapcar (lambda (a) (ignore-errors (shanks-check-resolve a t))) targs))
         (decide (lambda (s)
                   ;; t, nil or `maybe'
                   (let ((result t))
                     (dolist (r (let ((shanks-check--tparams (append (mapcar (lambda (tp) (cons (car tp) nil)) tps)
                                                                     shanks-check--tparams)))
                                  (shanks-check--guard-refinements (shanks-method-guarded s))))
                       (let* ((i (cl-position (car r) tps :key #'car))
                              (a (and i (nth i args))))
                         (cond ((or (null a) (shanks-check--mentions-param-p a)) (when (eq result t) (setq result 'maybe)))
                               ((not (shanks-check-subtype-p a (cdr r))) (setq result nil)))))
                     result)))
         (sure (cl-find-if (lambda (s) (eq (funcall decide s) t)) specs)))
    (if sure (list sure)
      (cons method (cl-remove-if-not (lambda (s) (funcall decide s)) specs)))))

(defun shanks-check--noalloc-problem (rtype method targs)
  "In a noalloc method, what is wrong with calling METHOD (with TARGS) on
RTYPE: `behaviour', `virtual' or nil (ponyc's check_noalloc_receiver)."
  (when (shanks-check--in-noalloc)
    (let ((name (shanks-method-name method)))
      (cl-labels
          ((concrete (ty) (and (eq (car-safe ty) 'nom)
                               (let ((e (shanks-check-entity (nth 1 ty))))
                                 (and e (memq (shanks-entity-kind e) '(class actor primitive struct))))))
           (methods-of (ty)
             (let ((found (ignore-errors (shanks-check-find-method ty name))))
               (and found (shanks-check--reachable-methods (car found) (cadr found) targs))))
           (check (ty)
             (shanks-case ty
               ((union . ts) (cl-some #'check ts))
               ((isect . ts)
                (let ((rs (mapcar #'check (cl-remove-if-not #'methods-of ts))))
                  (if (memq nil rs) nil (car rs))))
               ((arrow _ r) (check r))
               ((param n . _) (let ((c (cdr (assq n shanks-check--tparams))))
                                (and c (not (eq (car-safe c) 'param)) (check c))))
               (_ (cl-some (lambda (m)
                             (cond ((eq (shanks-method-kind m) 'be) 'behaviour)
                                   ((not (memq 'noalloc (shanks-method-annotations m))) 'virtual)))
                           (methods-of ty))))))
        (if (concrete rtype)
            (and (eq (shanks-method-kind method) 'be) 'behaviour)
          (check rtype))))))

(defun shanks-check--method-bare (method) (shanks-method-bare method))

(defun shanks-check--runtime-options-p (param)
  (let ((ty (ignore-errors (shanks-check-resolve (nth 1 param) t))))
    (and (eq (car-safe ty) 'nom) (eq (nth 1 ty) 'RuntimeOptions))))

(defun shanks-check--calls-non-primitive (method)
  "Whether METHOD's body calls a method of something that isn't a
primitive, there or in a method of a primitive that it calls (as far as
calls were resolved when the bodies were checked)."
  (let ((seen (list method)))
    (cl-labels
        ((walk (n)
           (when (consp n)
             (let ((found (and shanks-check-node-targets (gethash n shanks-check-node-targets))))
               (when found
                 (let ((m (car found)) (en (cadr found)))
                   (cond ((not (and en (eq (shanks-entity-kind en) 'primitive)))
                          (throw 'non-primitive t))
                         ((and (shanks-method-body m) (not (memq m seen)))
                          (push m seen)
                          (walk (shanks-method-body m)))))))
             (shanks-check--walk-children #'walk n))))
      (catch 'non-primitive (walk (shanks-method-body method)) nil))))

(defun shanks-check--final-sends (method)
  "Whether METHOD's body may send a message: call a behaviour, or make an
actor, there or in a method that it calls (as far as calls were
resolved when the bodies were checked)."
  (let ((seen nil))
    (cl-labels
        ((sends-in (body)
           (catch 'sends (walk body) nil))
         (walk (n)
           (when (consp n)
             (unless (memq (car n) '(lambda object))
               (let ((found (and shanks-check-node-targets (gethash n shanks-check-node-targets))))
                 (when found
                   (let ((m (car found)) (en (cadr found)))
                     (cond ((eq (shanks-method-kind m) 'be) (throw 'sends t))
                           ((and (eq (shanks-method-kind m) 'new) en
                                 (eq (shanks-entity-kind en) 'actor))
                            (throw 'sends t))
                           ((and (shanks-method-body m) (not (memq m seen)))
                            (push m seen)
                            (walk (shanks-method-body m)))))))
               (when (eq (car n) 'typeref)
                 (let* ((ty (ignore-errors (shanks-check-resolve (cadr n) t)))
                        (en (and (eq (car-safe ty) 'nom) (shanks-check-entity (nth 1 ty)))))
                   (when (and en (eq (shanks-entity-kind en) 'actor)) (throw 'sends t))))
               (shanks-check--walk-children #'walk n)))))
      (push method seen)
      (sends-in (shanks-method-body method)))))

(defun shanks-check--arg-types (args named)
  "The types of the ARGS (and NAMED), aliased, checked without reporting."
  (let ((shanks-check--errors nil)
        (shanks-check--state shanks-check--state)
        (shanks-check--env shanks-check--env))
    (mapcar (lambda (a) (shanks-check-alias (shanks-check-expr a)))
            (append args (mapcar #'cdr named)))))

(defun shanks-check--args-unknown (args named)
  (mapc #'shanks-check-expr args)
  (mapc (lambda (n) (shanks-check-expr (cdr n))) named)
  shanks-check-unknown)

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


(defun shanks-check--last-expr (expr)
  (if (eq (car-safe expr) 'seq) (shanks-check--last-expr (car (last expr))) expr))

(defun shanks-check--newref-p (expr)
  "Is EXPR a constructor call (or array literal) whose result could be
recovered to any capability?"
  (shanks-case expr
    ((typeref . _) t)
    ((array . _) (gethash expr shanks-check--sendable-args))
    ((call (:or (typeref . _) (dot (typeref . _) . _)) . _)
     (gethash expr shanks-check--sendable-args))
    (_ nil)))

(defun shanks-check--auto-recover (expr type target)
  "TYPE, recovered to TARGET's capability if EXPR allows it."
  (let ((target (if (eq (car-safe target) 'union)
                    ;; The member of a union with the same name, if any.
                    (or (cl-find-if (lambda (m) (and (eq (car-safe m) 'nom)
                                                     (eq (car-safe type) 'nom)
                                                     (eq (nth 1 m) (nth 1 type))))
                                    (cdr target))
                        target)
                  target)))
    (if (and (shanks-check--newref-p expr)
             (eq (car-safe type) 'nom) (eq (car-safe target) 'nom)
             (memq (nth 3 type) '(iso trn ref)))
        (list 'nom (nth 1 type) (nth 2 type) (nth 3 target) '^)
      type)))

(defvar shanks-check-explain nil
  "Non-nil to add the types involved to subtype errors, for debugging.")

(defun shanks-check--explain-error (judge &optional context)
  "Keep, for the editor's explanation of the error just reported, a trace
of JUDGE, a function asking the judgment that failed, and CONTEXT, the
rule premise that failed, if it came from one.  JUDGE runs now, while
the type parameters and the rest are in scope as they were.  Only when
`shanks-check-error-traces' is recording; it keeps (TRACE . CONTEXT)."
  (when shanks-check-error-traces
    (puthash (cdr (car shanks-check--errors))
             (cons (shanks-rules-trace judge) context)
             shanks-check-error-traces)))

(defun shanks-check-explanation-text (explanation)
  "EXPLANATION, as `shanks-check-error-traces' keeps it, as text."
  (shanks-rules-format-explanation (car explanation) (cdr explanation)
                                   #'shanks-check--show-value))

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

(defconst shanks-check-operator-methods
  '((+ . add) (- . sub) (* . mul) (/ . div) (% . rem) (%% . mod)
    (+~ . add_unsafe) (-~ . sub_unsafe) (*~ . mul_unsafe) (/~ . div_unsafe)
    (%~ . rem_unsafe) (%%~ . mod_unsafe)
    (<< . shl) (>> . shr) (<<~ . shl_unsafe) (>>~ . shr_unsafe)
    (== . eq) (!= . ne) (< . lt) (<= . le) (> . gt) (>= . ge)
    (==~ . eq_unsafe) (!=~ . ne_unsafe) (<~ . lt_unsafe) (<=~ . le_unsafe)
    (>~ . gt_unsafe) (>=~ . ge_unsafe)
    (and . op_and) (or . op_or) (xor . op_xor)))

;;; Assignment

(defun shanks-check--infer-local (rtype)
  "The type of a local declared without a type and given RTYPE."
  (shanks-case rtype
    ((lit 'int) (if (shanks-check-entity 'I64) '(nom I64 nil val nil) shanks-check-unknown))
    ((lit 'float) (if (shanks-check-entity 'F64) '(nom F64 nil val nil) shanks-check-unknown))
    ((jump) shanks-check-unknown)
    (_ (shanks-check-alias rtype))))

(defun shanks-check--extract (cap eph ftype)
  "The type of the old value of a field of FTYPE, taken out of an object
reached through CAP (EPH) by assigning to the field: a destructive read."
  (shanks-let (((c . e) (shanks-check-cap-aliasing cap eph)))
    (cond
     ((and (memq c '(iso trn)) (null e)) (shanks-check--extract-isolated c ftype))
     ((eq c 'ref) (shanks-check-consume-type ftype))
     (t (shanks-check-consume-type (shanks-check--view cap eph ftype))))))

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

(defun shanks-check--bind-pattern (pattern)
  (shanks-case pattern
    ((:pred symbolp) (shanks-check--define pattern shanks-check-unknown 'let t))
    ((:pred (lambda (p) (and (consp p) (symbolp (car p)) (not (memq (car p) '(let var ref tuple))))))
     ;; A for loop's (a, b, c)
     (mapc #'shanks-check--bind-pattern pattern))
    (((let var)@kind name type)
     (shanks-check--define name (if type (shanks-check-resolve type) shanks-check-unknown) kind t))
    ((ref name) (shanks-check--define name shanks-check-unknown 'let t))
    ((tuple . ps) (mapc #'shanks-check--bind-pattern ps))
    (_ nil)))

(defun shanks-check--pattern-type (pattern)
  "The type a match pattern accepts, or nil if it may not match all of
one.  `true' and `false' stand for the two Bools."
  (shanks-case pattern
    (((let var) _ type) (if type (shanks-check-resolve type t) shanks-check-unknown))
    ;; A value: only a primitive's, without an eq of its own, is all of
    ;; its type (ponyc's sugar pass).
    ((typeref type)
     (let* ((ty (shanks-check-resolve type t))
            (e (and (eq (car-safe ty) 'nom) (shanks-check-entity (nth 1 ty)))))
       (cond ((or (null e) (not shanks-check--covering)) ty)
             ((and (eq (shanks-entity-kind e) 'primitive)
                   (not (cl-find 'eq (shanks-entity-method-list e) :key #'shanks-method-name)))
              ty))))
    ((dontcare) shanks-check-unknown)
    ((lit 't) 'true)
    ((lit 'nil) 'false)
    ((tuple . ps)
     (let ((ts (mapcar #'shanks-check--pattern-type ps)))
       (and (cl-every #'identity ts) (cons 'tuple ts))))
    (_ nil)))

(defun shanks-check--bool-p (type)
  (and (eq (car-safe type) 'nom) (eq (nth 1 type) 'Bool)))

(defun shanks-check--covers-p (pattern-type member)
  "Does a pattern of PATTERN-TYPE match every value of type MEMBER?"
  (when (eq (car-safe pattern-type) 'arrow)
    ;; A viewpoint changes only capabilities, which a match doesn't test.
    (setq pattern-type (nth 2 pattern-type)))
  (cond ((or (shanks-check-unknown-p pattern-type) (shanks-check-unknown-p member)) t)
        ((memq pattern-type '(true false)) (eq pattern-type member))
        ((memq member '(true false))
         (shanks-check-subtype-p '(nom Bool nil tag nil) (shanks-check-with-cap pattern-type 'tag)))
        ((and (eq (car-safe member) 'tuple) (eq (car-safe pattern-type) 'tuple))
         (and (= (length member) (length pattern-type))
              (cl-every #'shanks-check--covers-p (cdr pattern-type) (cdr member))))
        ((or (eq (car-safe member) 'tuple) (eq (car-safe pattern-type) 'tuple)) nil)
        (t (shanks-check-subtype-p (shanks-check-with-cap member 'tag)
                                   (shanks-check-with-cap pattern-type 'tag)))))

(defun shanks-check--members (type)
  "The alternatives TYPE is made of: union members, for a tuple of
unions every combination, and for Bool true and false."
  (shanks-case type
    ((union . ts) (apply #'append (mapcar #'shanks-check--members ts)))
    ((arrow _ r) (shanks-check--members r))
    ((param . _)
     (let ((bound (shanks-check--param-bound type)))
       (if (shanks-check--bool-p bound) (list 'true 'false) (list type))))
    ((tuple . ts)
     (let ((combos (list nil)))
       (dolist (elem ts)
         (let ((ms (shanks-check--members elem)))
           (setq combos (cl-loop for c in combos
                                 append (mapcar (lambda (m) (append c (list m))) ms)))
           ;; As ponyc: past 256 combinations, a tuple isn't expanded.
           (when (> (length combos) 256) (throw 'shanks-check--too-many nil))))
       (mapcar (lambda (c) (cons 'tuple c)) combos)))
    (_ (if (shanks-check--bool-p type) (list 'true 'false) (list type)))))

(defun shanks-check--exhaustive-p (subject cases)
  "Do the CASES, without guards, between them match every SUBJECT?"
  (let* ((shanks-check--covering t)
         (unguarded (cl-remove-if #'cadr cases))
         (ptypes (delq nil (mapcar (lambda (c) (shanks-check--pattern-type (car c))) unguarded))))
    (or
     ;; Not knowing what is matched, assume the cases cover it rather
     ;; than add a None that may not be there.
     (and (shanks-check-unknown-p subject) ptypes t)
     (and ptypes
          (let ((members (catch 'shanks-check--too-many (shanks-check--members subject))))
            (and members
                 (cl-every (lambda (m) (cl-some (lambda (p) (shanks-check--covers-p p m)) ptypes))
                           members)))))))

(defun shanks-check--concrete-p (type)
  (and (eq (car-safe type) 'nom)
       (let ((e (shanks-check-entity (nth 1 type))))
         (and e (memq (shanks-entity-kind e) '(class primitive actor struct))))))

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

(defun shanks-check--match-pattern (pattern &optional operand written)
  "Check PATTERN, matched against a value of type OPERAND (WRITTEN, as
the program writes it, if known)."
  (shanks-case pattern
    (((let var) _ type)
     (when (and type operand)
       (shanks-check--check-capture operand (shanks-check-resolve type t) (or written t)))
     (shanks-check--bind-pattern pattern))
    ((tuple . ps)
     ;; Taken out of a value that isn't a tuple, the tuple as a whole
     ;; must be one that can be matched.
     (let ((ptype (shanks-check--pattern-type pattern)))
       (when (and operand ptype (not (eq (car-safe operand) 'tuple)))
         (shanks-check--check-capture operand ptype nil)))
     (cl-loop for p in ps
              for i from 1
              do (shanks-check--match-pattern
                  p (and (eq (car-safe operand) 'tuple) (nth i operand))
                  (and (eq (car-safe written) 'tuple) (nth i written)))))
    ((dontcare) nil)
    (_ (shanks-check-expr pattern))))

(defun shanks-check--array-element-type (expect)
  "The element type an array literal gets from the type EXPECT."
  (shanks-case expect
    ((nom 'Array (:list a) _ _) a)
    ((param n _ _)
     (let ((c (cdr (assq n shanks-check--tparams))))
       (and c (shanks-check--array-element-type c))))
    (((union isect) . ts)
     (let ((found (delq nil (mapcar #'shanks-check--array-element-type ts))))
       (and (= (length found) 1) (car found))))))

;;; Methods and entities

(defun shanks-check-method (entity method)
  (let* ((shanks-check--entity entity)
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
         (shanks-check--this (list 'nom (shanks-entity-name entity)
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
            (let ((shanks-check--this (list 'nom (shanks-entity-name entity) nil 'ref nil))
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
            (when (cdr specs)
              (shanks-check--method-group-rules
               (mapcar (lambda (s) (shanks-check--guard-key (shanks-method-guarded s) s)) specs)))))))))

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
               ((/= (length (shanks-method-params default)) (length (shanks-method-params s)))
                "specialization has a different number of parameters than the default")))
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

(defun shanks-check-modules (modules &optional builtin-modules)
  "Check MODULES, with the types of BUILTIN-MODULES (checked less) also
in scope.  Return the errors, in order: (FILE LINE MESSAGE)."
  (let ((shanks-check--entities (make-hash-table :test 'eq))
        (shanks-check--package-entities (make-hash-table :test 'equal))
        (shanks-check--file-uses (make-hash-table :test 'equal))
        ;; Rules recurse as deeply as the types they compare.
        (max-lisp-eval-depth (max max-lisp-eval-depth 20000))
        (shanks-check--errors nil)
        (shanks-check--tparams nil))
    ;; The program's own types first, then the others in the order given;
    ;; the first definition of a name wins.
    (when shanks-check-node-types
      (setq shanks-check-last-entities shanks-check--entities))
    (dolist (m (append modules builtin-modules))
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
    (let ((shanks-check-node-targets (or shanks-check-node-targets (make-hash-table :test 'eq))))
      (dolist (m modules)
        (let ((shanks-check--file (shanks-module-file m))
              (shanks-check--line 1))
          ;; A package alias is a name too.
          (dolist (u (shanks-module-uses m))
            (when (and (consp u) (cadr u))
              (shanks-check--name-ok-rules (if (stringp (cadr u)) (intern (cadr u)) (cadr u)))))
          (dolist (e (shanks-module-entities m))
            (shanks-check-entity-definition e))))
      ;; ponyc's finaliser pass: with every body checked, what each call
      ;; calls is known.
      (dolist (m modules)
        (let ((shanks-check--file (shanks-module-file m)))
          (dolist (e (shanks-module-entities m))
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
      (when (cl-some (lambda (e) (not (shanks-check--verify-error-p (nth 2 e)))) errors)
        (setq errors (cl-remove-if (lambda (e) (shanks-check--verify-error-p (nth 2 e))) errors)))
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
  (let ((real (and shanks-check-builtin-directory
                   (let ((d (expand-file-name name (file-name-directory
                                                    (directory-file-name shanks-check-builtin-directory)))))
                     (and (file-directory-p d) d)))))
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
         (modules (let ((shanks--package "$main"))
                    (mapcar #'shanks-parse-file files))))
    (shanks-check-program modules dir)))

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
    (shanks-syntax-error (list (list "main.pony" (nth 2 err) (or (nth 3 err) (nth 1 err)))))))

(defconst shanks-check--name-errors
  '("can't find" "can't reuse name" "type arguments" "outside its constraint"
    "undefined variable" "consumed" "not assigned a value" "must be in a loop"
    "unreachable code" "can't read from '_'" "can't reassign to a let local"
    "let or embed definition more than once" "this parameter must be sendable"
    "left side must be something that can be assigned to"
    "differs only in case from"
    "constraint contains a tuple" "constraint contains an arrow type"
    "consuming a field is only allowed if it is reassigned in the same expression"
    "You can't consume an expression that isn't local")
  "Errors that ponyc reports before its expr pass.")

(defconst shanks-check--early-errors
  '("which differs from 'this' only by case"
    "can only use 'this' for a viewpoint in a box function"
    "cannot specify bareness" "cannot specify receiver capability"
    "cannot specify return type" "cannot specify ?" "cannot specify body"
    "must specify body" "s are not allowed" "a bare method cannot be partial"
    "a bare lambda can only" "a bare lambda cannot"
    "a 'noalloc' annotation cannot appear on an interface method")
  "Errors that ponyc reports in its syntax and scope passes, which
Shanks's checker finds too.")

(defun shanks-check--errors-matching (errors messages)
  (cl-remove-if-not (lambda (e) (cl-some (lambda (m) (string-match-p (regexp-quote m) (nth 2 e)))
                                         messages))
                    errors))

(defun shanks-check--errors-by-pass (errors pass)
  "The ERRORS that ponyc would report when stopping after PASS."
  (cond
   ((equal pass "parse") nil)
   ((member pass '("syntax" "sugar" "scope" "import"))
    (shanks-check--errors-matching errors shanks-check--early-errors))
   ((member pass '("name" "flatten" "traits" "docs" "refer"))
    (shanks-check--errors-matching errors (append shanks-check--early-errors
                                                  shanks-check--name-errors)))
   ;; ponyc's verify pass comes after expr.
   ((equal pass "expr")
    (cl-remove-if (lambda (e) (shanks-check--verify-error-p (nth 2 e))) errors))
   (t errors)))

(defun shanks-check-oracle (&optional file-filter verbose)
  "Run ponyc's unit tests for the type checker, as extracted by
tools/extract-ponyc-tests.py and loaded first, and report how often the
checker agrees.  FILE-FILTER, a regexp, limits
the test files.  VERBOSE lists disagreements."
  (let ((compile-ok 0) (compile-n 0) (reject-ok 0) (reject-n 0) (exact 0) (errors-n 0)
        (crashes 0) (false-errors (make-hash-table :test 'equal))
        (missed (make-hash-table :test 'equal))
        (builtin (let ((shanks--package "builtin"))
                   (shanks-parse-string shanks-oracle-builtin "builtin.pony")))
        (real-builtin (shanks-check-real-builtin)))
    (dolist (c shanks-oracle-cases)
      (shanks-let (((file name kind pass src expected real) c))
        (when (and (or (null file-filter) (string-match-p file-filter file))
                   (or (not real) real-builtin))
          (let ((errs (condition-case err
                          (let ((module (let ((shanks--package "$main"))
                                          (shanks-parse-string src "main.pony"))))
                            (shanks-check--errors-by-pass
                             (shanks-check-modules (list module)
                                                   (if real real-builtin (list builtin)))
                             pass))
                        (shanks-syntax-error (list (list nil nil (or (nth 3 err) (nth 1 err)))))
                        (error (cl-incf crashes)
                               (when verbose (message "CRASH %s: %S" name err))
                               nil))))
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
