;;; shanks-rules.el --- Inference rules, compiled to Elisp  -*- lexical-binding: t -*-

;; Type systems are usually defined by inference rules: premises above
;; a line, a conclusion below it.  This file lets them be written that
;; way in Lisp, and compiles them into ordinary functions:
;;
;;   (shanks-defrules ⊑
;;     (Sub-Top  (if (not (and (eq ε′ '^) (not (eq ε '^)))))
;;               ─────────────────────────────
;;               (⊑ κ ε tag ε′))
;;     ...)
;;
;; A judgment is declared first, with the modes of its positions: an
;; `in' position is matched by the rule's conclusion, an `out' position
;; is computed by it.  A judgment with only `in' positions is a
;; predicate; one with `out' positions returns the list of its outputs,
;; or nil if no rule applies.
;;
;; Conclusions are patterns.  In them, and in the patterns of premises:
;;   - a symbol declared with `shanks-rules-literals' (such as `union',
;;     `iso' or `^') stands for itself, as do nil, t, numbers and
;;     keywords;
;;   - `_' matches anything;
;;   - (or P ...) matches any of the patterns P;
;;   - (@ X P) matches P and names the whole X;
;;   - any other symbol is a metavariable: it matches anything, and a
;;     second use must match an equal value;
;;   - (P . Q) matches a cons.
;;
;; Premises, tried in order, each binding what later ones may use:
;;   (J A ...)            another judgment holds; for its `out'
;;                        positions, A are patterns to match
;;   (if EXPR)            a side condition, any Lisp expression
;;   (expect PREMISE FORMAT ARG...)
;;                        PREMISE should hold; if it doesn't, report an
;;                        error (the judgment's :report function, called
;;                        with the message and a function that asks
;;                        PREMISE again, for explaining it) and go on
;;   (do EXPR...)         evaluate, for an effect (on a context kept
;;                        outside the rules, such as a checker's)
;;   (when EXPR)          the same as if, but part of whether the rule fits
;;                        the goal at all: put first, it says which
;;                        cases a rule is for, and explanations
;;                        (`shanks-rules-format-trace') leave out rules
;;                        whose `when' fails
;;   (≡ P EXPR)           EXPR's value matches pattern P
;;   (¬ PREMISE ...)      the premises do not hold together
;;   (∀ X ∈ EXPR PREMISE ...)   the premises hold for every element
;;   (∃ X ∈ EXPR PREMISE ...)   ... for some element
;;   (with MACRO ((KEY EXPR)...) PREMISE ...)   the premises, inside
;;                        (MACRO ((KEY VALUE)...) BODY), which the host
;;                        defines to give the parts KEY of its context
;;                        those values while BODY runs; what the premises
;;                        bind stays bound after
;;
;; Rules are tried in order and the first that applies gives the result.
;; Inside expressions, a judgment's helpers (short names for Lisp
;; functions, such as Δ for a type parameter's constraint) may be used.
;;
;; The source of every rule is kept, so that `shanks-rules-describe'
;; can show a judgment's rules typeset in text, and
;; `shanks-rules-latex' in LaTeX for mathpartir.

(require 'shanks-match)
(require 'cl-lib)
(require 'pcase)

(defvar shanks-rules-literal-symbols nil
  "Symbols that stand for themselves in rule patterns.")

(defmacro shanks-rules-literals (&rest symbols)
  "Declare SYMBOLS to stand for themselves in rule patterns."
  `(eval-and-compile
     (dolist (s ',symbols) (cl-pushnew s shanks-rules-literal-symbols))))

(defvar shanks-rules-judgments nil
  "Alist of judgment names to their declarations, a plist.")

(defmacro shanks-defjudgment (name modes &rest props)
  "Declare judgment NAME with MODES, a list of `in' and `out'.
PROPS: :function, the name of the Elisp function the rules compile to;
:call, the function premises call (by default the same; it may be a
wrapper that adds caching or leniency); :notation, a format string for
showing the judgment, with one %s per position; :form, metavariables
to show it with in descriptions; :helpers, an alist of
short names usable in the rules' expressions to the functions they
stand for; :coinductive, non-nil if a goal may be assumed while it is
being proved (for recursive types); :report, the function that `expect'
premises call with a message and a function that asks the failed
premise again; :traced, `no' for a judgment whose rules have effects,
so must never be asked again to explain something; :total, non-nil if
some rule should always apply, so that it is an error if none does
(which catches a rule that can't match as intended); :doc, a description."
  (declare (indent 2))
  `(eval-and-compile
     (setf (alist-get ',name shanks-rules-judgments)
           (list :modes ',modes ,@(mapcar (lambda (x) (if (keywordp x) x `',x)) props)))))

(defvar shanks-rules--judgment nil
  "While compiling rules: the judgment they are for.")

(defvar shanks-rules--goal)            ; bound by each judgment's function

(defvar shanks-rules--rule nil
  "While compiling a rule: its name.")

(defun shanks-rules--mentions-p (form var)
  "Whether VAR occurs in FORM."
  (cond ((eq form var) t)
        ((consp form) (or (shanks-rules--mentions-p (car form) var)
                          (shanks-rules--mentions-p (cdr form) var)))))

(defun shanks-rules--get (judgment prop)
  (plist-get (alist-get judgment shanks-rules-judgments) prop))

(defun shanks-rules--line-p (x)
  "Is X the line between premises and conclusion: a symbol of ─?"
  (and (symbolp x) x (string-match-p "\\`\\(?:[─—]+\\|-\\{3,\\}\\)\\'" (symbol-name x))))

(defun shanks-rules--split (rule)
  "RULE as (NAME PREMISES CONCLUSION)."
  (let* ((name (car rule))
         (body (cdr rule))
         (line (cl-position-if #'shanks-rules--line-p body)))
    (unless line (error "Rule %s has no line" name))
    (list name (cl-subseq body 0 line) (car (last body)))))

;;; Patterns

(defun shanks-rules--literal-p (x)
  (or (null x) (eq x t) (keywordp x) (numberp x) (stringp x)
      (memq x shanks-rules-literal-symbols)))

(defun shanks-rules--pattern (p bound)
  "The pcase pattern for rule pattern P.  BOUND is a cons whose car is
the list of metavariables bound so far; new ones are added to it."
  (cond
   ((eq p '_) '_)
   ((shanks-rules--literal-p p) (if (symbolp p) `',p p))
   ((symbolp p)
    (if (memq p (car bound))
        (let ((g (gensym (symbol-name p))))
          `(and ,g (guard (equal ,g ,p))))
      (push p (car bound))
      p))
   ((and (consp p) (eq (car p) 'or))
    `(or ,@(mapcar (lambda (q) (shanks-rules--pattern q bound)) (cdr p))))
   ((and (consp p) (eq (car p) '@))
    (let ((var (shanks-rules--pattern (nth 1 p) bound)))
      `(and ,var ,(shanks-rules--pattern (nth 2 p) bound))))
   ((consp p)
    (list '\` (shanks-rules--backquote p bound)))
   (t (error "Bad rule pattern %S" p))))

(defun shanks-rules--backquote (p bound)
  (cond
   ((null p) nil)
   ((consp p)
    (cons (if (and (consp (car p)) (not (memq (car (car p)) '(or @))))
              (shanks-rules--backquote (car p) bound)
            (list '\, (shanks-rules--pattern (car p) bound)))
          (if (and (consp (cdr p)) (not (memq (car (cdr p)) '(or @))))
              (shanks-rules--backquote (cdr p) bound)
            (if (null (cdr p)) nil
              (list '\, (shanks-rules--pattern (cdr p) bound))))))
   (t (list '\, (shanks-rules--pattern p bound)))))

;;; Compiling rules

(defun shanks-rules--expr (expr helpers)
  "EXPR with HELPERS' short names replaced by their functions, and
literal symbols standing for themselves."
  (cond
   ((and (symbolp expr) expr (not (eq expr t)) (not (keywordp expr))
         (memq expr shanks-rules-literal-symbols))
    `',expr)
   ((and (consp expr) (eq (car expr) 'quote)) expr)
   ((and (consp expr) (symbolp (car expr)) (assq (car expr) helpers))
    (cons (cdr (assq (car expr) helpers))
          (mapcar (lambda (e) (shanks-rules--expr e helpers)) (cdr expr))))
   ;; The first output of a judgment with one: its value function.
   ((and (consp expr) (eq (car expr) 'car) (consp (cadr expr)) (symbolp (car (cadr expr)))
         (shanks-rules--get (car (cadr expr)) :value-function))
    (cons (shanks-rules--get (car (cadr expr)) :value-function)
          (mapcar (lambda (e) (shanks-rules--expr e helpers)) (cdr (cadr expr)))))
   ;; A judgment used as a function: its outputs, or whether it holds.
   ((and (consp expr) (symbolp (car expr)) (shanks-rules--get (car expr) :function))
    (cons (or (shanks-rules--get (car expr) :call) (shanks-rules--get (car expr) :function))
          (mapcar (lambda (e) (shanks-rules--expr e helpers)) (cdr expr))))
   ((and (consp expr) (eq (car expr) 'lambda))
    `(lambda ,(cadr expr) ,@(mapcar (lambda (e) (shanks-rules--expr e helpers)) (cddr expr))))
   ((and (consp expr) (eq (car expr) 'cond))
    (cons 'cond (mapcar (lambda (c) (mapcar (lambda (e) (shanks-rules--expr e helpers)) c)) (cdr expr))))
   ;; A list function given a fn of one parameter: a loop, with no
   ;; closure to make.
   ((and (consp expr) (memq (car expr) '(mapcar cl-remove-if-not cl-remove-if cl-some shanks-rules--all))
         (= (length expr) 3)
         (eq (car-safe (nth 1 expr)) 'lambda)
         (= (length (cadr (nth 1 expr))) 1) (symbolp (car (cadr (nth 1 expr))))
         (= (length (cddr (nth 1 expr))) 1))
    (let ((v (car (cadr (nth 1 expr))))
          (body (shanks-rules--expr (car (cddr (nth 1 expr))) helpers))
          (l (shanks-rules--expr (nth 2 expr) helpers)))
      (shanks-rules--loop (car expr) v body l)))
   ((consp expr)
    (cons (car expr) (mapcar (lambda (e) (shanks-rules--expr e helpers)) (cdr expr))))
   (t expr)))

(defun shanks-rules--loop (f v body l)
  "The loop that F, a list function, does with (lambda (V) BODY) over L."
  (pcase f
    ('mapcar `(cl-loop for ,v in ,l collect ,body))
    ('cl-remove-if-not `(cl-loop for ,v in ,l when ,body collect ,v))
    ('cl-remove-if `(cl-loop for ,v in ,l unless ,body collect ,v))
    ('cl-some `(cl-loop for ,v in ,l thereis ,body))
    ('shanks-rules--all `(cl-loop for ,v in ,l always ,body))))

(defun shanks-rules--premises (premises rest helpers bound)
  "Code that checks PREMISES in order and then evaluates REST."
  (if (null premises)
      rest
    (let* ((p (car premises))
           (more (lambda () (shanks-rules--premises (cdr premises) rest helpers bound)))
           (head (car-safe p)))
      (shanks-case head
        ((:or 'if 'when) `(and ,(shanks-rules--expr (cadr p) helpers) ,(funcall more)))
        ;; (expect PREMISE FORMAT ARG...): if PREMISE fails, report the
        ;; error, and go on as if it held.
        ('expect
         (let* ((premise (nth 1 p))
                (holds (shanks-rules--premises (list premise) t helpers (list (car bound))))
                (report (or (shanks-rules--get shanks-rules--judgment :report)
                            (error "Judgment %s has no :report for %S" shanks-rules--judgment p)))
                ;; The metavariables the premise mentions, for showing it.
                (vars (cl-remove-if-not (lambda (v) (shanks-rules--mentions-p premise v))
                                        (reverse (car bound)))))
           `(progn (unless ,holds
                     (,report (format ,@(mapcar (lambda (e) (shanks-rules--expr e helpers)) (nthcdr 2 p)))
                              (lambda () ,holds)
                              (list :judgment ',shanks-rules--judgment :rule ',shanks-rules--rule
                                    :premise ',premise
                                    :written ',(shanks-rules--written-premise
                                                shanks-rules--judgment shanks-rules--rule p premise)
                                    :bindings (list ,@(mapcar (lambda (v) `(cons ',v ,v)) vars)))))
                   ,(funcall more))))
        ;; (do EXPR...): evaluate, for an effect on the context.
        ('do `(progn ,@(mapcar (lambda (e) (shanks-rules--expr e helpers)) (cdr p)) ,(funcall more)))
        ;; Where a trace notes that the rule fits (`shanks-rules-trace').
        (:matched `(progn (shanks-rules--note-match) ,(funcall more)))
        ('≡ (let* ((before (car bound))
                   (pat (shanks-rules--pattern (nth 1 p) bound)))
              `(pcase ,(shanks-rules--expr (nth 2 p) helpers)
                 (,pat ,(shanks-rules--ignoring (car bound) before (funcall more))))))
        ('¬ `(and (not ,(shanks-rules--premises (cdr p) t helpers (list (car bound))))
                  ,(funcall more)))
        ('with
         (shanks-let* (((_ macro bindings . body) p)
                       (before (car bound))
                       (inner (shanks-rules--premises body '(shanks-rules--with-rest) helpers bound))
                       (new (reverse (cl-set-difference (car bound) before)))
                       (inner (cl-subst (if new `(cons t (list ,@new)) t) '(shanks-rules--with-rest) inner :test #'equal)))
           (if (null new)
               `(and (,macro ,(mapcar (lambda (b) (list (car b) (shanks-rules--expr (cadr b) helpers))) bindings)
                             ,inner)
                     ,(funcall more))
           `(pcase (,macro ,(mapcar (lambda (b) (list (car b) (shanks-rules--expr (cadr b) helpers))) bindings)
                           ,inner)
              (,(list '\` (cons t (mapcar (lambda (v) (list '\, v)) new)))
               ,(shanks-rules--ignoring (car bound) before (funcall more)))))))
        ((:or '∀ '∃)
         (shanks-let (((:case (_ var '∈ list . body)) p))
           `(and ,(shanks-rules--loop (if (eq head '∀) 'shanks-rules--all 'cl-some) var
                                      (shanks-rules--premises body t helpers (list (cons var (car bound))))
                                      (shanks-rules--expr list helpers))
                 ,(funcall more))))
        ((:pred (lambda (h) (assq h shanks-rules-judgments)))
         (let* ((modes (shanks-rules--get head :modes))
                (fn (or (shanks-rules--get head :call) (shanks-rules--get head :function)))
                (args (cdr p))
                (ins (cl-loop for m in modes for a in args
                              when (eq m 'in) collect (shanks-rules--expr a helpers)))
                (outs (cl-loop for m in modes for a in args when (eq m 'out) collect a)))
           (unless (= (length args) (length modes))
             (error "Premise %S has %d arguments, not %d" p (length args) (length modes)))
           (cond
            ((null outs)
               `(and (,fn ,@ins) ,(funcall more)))
            ((and (= (length outs) 1) (shanks-rules--get head :value-function)
                  (shanks-rules--get head :total))
             ;; A total judgment always gives its one output.
             (let* ((before (car bound))
                    (pat (shanks-rules--pattern (car outs) bound)))
               `(pcase (,(shanks-rules--get head :value-function) ,@ins)
                  (,pat ,(shanks-rules--ignoring (car bound) before (funcall more))))))
            (t
             (let* ((before (car bound))
                    (pat (list '\` (mapcar (lambda (o) (list '\, (shanks-rules--pattern o bound))) outs))))
               `(pcase (,fn ,@ins)
                  (,pat ,(shanks-rules--ignoring (car bound) before (funcall more)))))))))
        (_ (error "Unknown premise %S" p))))))

(defun shanks-rules--ignoring (now before body)
  "BODY, not warning that the metavariables in NOW but not BEFORE go
unused: a rule names what it matches whether or not it uses it."
  (let ((new (cl-set-difference now before)))
    (if new `(progn (ignore ,@new) ,body) body)))

(defun shanks-rules--compile-rule (judgment rule _args &optional traced value)
  "Code that applies RULE for JUDGMENT to the goal: the list of its
inputs (_ARGS), which the judgment's function binds to
`shanks-rules--goal'.  The code gives t, or the list of outputs, if
the rule applies, nil if not.  TRACED
means to note in the trace when the rule's conclusion fits.  VALUE, for
a judgment with one output, means to set `shanks-rules--out' to it and
give t instead."
  (shanks-let* (((_name premises conclusion) (shanks-rules--split rule))
               (modes (shanks-rules--get judgment :modes))
               (helpers (shanks-rules--get judgment :helpers))
               (positions (cdr conclusion))
               (bound (list nil)))
    (unless (eq (car conclusion) judgment)
      (error "Rule %s concludes %S, not %s" (car rule) (car conclusion) judgment))
    (unless (= (length positions) (length modes))
      (error "Rule %s: %d positions, not %d" (car rule) (length positions) (length modes)))
    (let* ((in-patterns (cl-loop for m in modes for p in positions
                                 when (eq m 'in) collect (shanks-rules--pattern p bound)))
           (outs (cl-loop for m in modes for p in positions
                          when (eq m 'out)
                          collect (if (and (symbolp p) (memq p shanks-rules-literal-symbols))
                                      `',p
                                    (shanks-rules--expr p helpers))))
           (rest (cond (value `(progn (setq shanks-rules--out ,(car outs)) t))
                       (outs `(list ,@outs))
                       (t t))))
      (let ((matched (car bound))
            (shanks-rules--rule (car rule)))
        `(pcase shanks-rules--goal
           (,(list '\` (mapcar (lambda (p) (list '\, p)) in-patterns))
            ,(shanks-rules--ignoring
              matched nil
              (shanks-rules--premises
               (if traced
                   ;; The rule fits once its conclusion matches and its
                   ;; leading `when' conditions hold.
                   (let ((whens (cl-loop for p in premises while (eq (car-safe p) 'when) collect p)))
                     (append whens '((:matched)) (nthcdr (length whens) premises)))
                 premises)
               rest helpers bound))))))))

(defmacro shanks-defrules (judgment &rest rules)
  "Define the rules of JUDGMENT, and the function they compile to."
  (declare (indent 1))
  (let* ((modes (shanks-rules--get judgment :modes))
         (fn (shanks-rules--get judgment :function))
         (args (cl-loop for m in modes for i from 1
                        when (eq m 'in) collect (intern (format "in%d" i)))))
    (unless fn (error "Judgment %s has no :function" judgment))
    (let* ((shanks-rules--judgment judgment)
           ;; A value function made here, not one the host gives.
           (vfn (and (not (shanks-rules--get judgment :call))
                     (shanks-rules--get judgment :value-function)))
           ;; A total judgment with one output is its value function's
           ;; output, in a list.
           (plain (if (and vfn (shanks-rules--get judgment :total))
                      `(list (,vfn ,@args))
                    `(or ,@(mapcar (lambda (r) (shanks-rules--compile-rule judgment r args)) rules))))
           ;; While tracing (`shanks-rules-trace'), the same rules, each
           ;; attempt noted.
           (traced `(shanks-rules--traced
                     ',judgment (list ,@args)
                     (lambda (try)
                       (or ,@(mapcar (lambda (r)
                                       `(funcall try ',(car r)
                                                 (lambda ()
                                                   ,(shanks-rules--compile-rule judgment r args t))))
                                     rules)))))
           (body (if (and vfn (shanks-rules--get judgment :total))
                     (if (eq (shanks-rules--get judgment :traced) 'no)
                         plain
                       `(if shanks-rules--tracing
                            (let ((shanks-rules--goal (list ,@args))) ,traced)
                          ,plain))
                   `(let ((shanks-rules--goal (list ,@args)))
                    ,(let ((tried (if (eq (shanks-rules--get judgment :traced) 'no)
                                      plain
                                    `(if shanks-rules--tracing ,traced ,plain))))
                       (if (and (shanks-rules--get judgment :total) (not vfn))
                           `(or ,tried
                                (error "No rule of %s applies to %S" ',judgment shanks-rules--goal))
                         tried)))))
           (assumed (intern (format "%s--assumed" fn))))
      `(progn
         ,@(when vfn
             ;; The one output, set by the rule that applies: no list
             ;; to make.  While tracing, by way of the function above.
             (let* ((compute
                     `(if (or ,@(mapcar (lambda (r) (shanks-rules--compile-rule judgment r args nil t)) rules))
                          shanks-rules--out
                        ,(if (shanks-rules--get judgment :total)
                             `(error "No rule of %s applies to %S" ',judgment shanks-rules--goal)
                           nil)))
                    (cache (intern (format "%s--cache" vfn))))
               `(,@(when (shanks-rules--get judgment :cached)
                     `((defvar ,cache (make-hash-table :test 'equal)
                         ,(format "The outputs of %s remembered, by its inputs." judgment))))
                 (defun ,vfn ,args
                   ,(format "The output of the judgment %s, by its rules." judgment)
                   (if ,(if (eq (shanks-rules--get judgment :traced) 'no) nil 'shanks-rules--tracing)
                       (car (,fn ,@args))
                     (let ((shanks-rules--goal (list ,@args)) (shanks-rules--out nil))
                       ,(if (shanks-rules--get judgment :cached)
                            `(let ((hit (gethash shanks-rules--goal ,cache 'shanks-rules--none)))
                               (if (eq hit 'shanks-rules--none)
                                   (puthash shanks-rules--goal ,compute ,cache)
                                 hit))
                          compute)))))))
         (put ',judgment 'shanks-rules ',rules)
         ,@(when (shanks-rules--get judgment :coinductive)
             `((defvar ,assumed nil
                 ,(format "Goals of %s assumed while they are being proved." judgment))))
         (defun ,fn ,args
           ,(format "The judgment %s, by its rules (see `shanks-rules-describe')." judgment)
           ,(if (shanks-rules--get judgment :coinductive)
                ;; Coinductive: a goal met again while proving it holds.
                `(let ((goal (list ,@args)))
                   (or (and (member goal ,assumed) t)
                       (let ((,assumed (cons goal ,assumed)))
                         ,body)))
              body))))))

;;; Tracing
;;
;; To explain why a judgment fails, `shanks-rules-trace' runs code with
;; every judgment's rules noting what they try: for each call of a
;; judgment, its arguments, its result and the rules attempted; for each
;; attempt, its result and the judgments its premises called.

(cl-defstruct (shanks-rules-call (:constructor shanks-rules--make-call (judgment args)))
  "A judgment called during a trace."
  judgment args result attempts)

(cl-defstruct (shanks-rules-attempt (:constructor shanks-rules--make-attempt (rule)))
  "A rule tried during a trace: RULE is its name, nil for the top.
MATCHED is whether its conclusion fit, so that its premises were tried."
  rule result calls matched)



(defvar shanks-rules--tracing nil
  "While tracing, the attempt whose premises are being proved.")

(defun shanks-rules--note-match ()
  (setf (shanks-rules-attempt-matched shanks-rules--tracing) t))

(defun shanks-rules-trace (thunk)
  "Call THUNK, noting each judgment it uses and the rules they try.
Return the trace: a `shanks-rules-attempt' whose calls are the
judgments THUNK called, and whose result is THUNK's."
  (let* ((top (shanks-rules--make-attempt nil))
         (result (let ((shanks-rules--tracing top)) (funcall thunk))))
    (setf (shanks-rules-attempt-result top) result
          (shanks-rules-attempt-calls top) (nreverse (shanks-rules-attempt-calls top)))
    top))

(defun shanks-rules--traced (judgment args rules)
  "Prove JUDGMENT of ARGS, noting it in the trace.  RULES is called with
a function TRY, which RULES calls with each rule's name and a function
that tries the rule."
  (let ((call (shanks-rules--make-call judgment args)))
    (push call (shanks-rules-attempt-calls shanks-rules--tracing))
    (let ((result
           (funcall rules
                    (lambda (rule try)
                      (let* ((attempt (shanks-rules--make-attempt rule))
                             (r (progn (push attempt (shanks-rules-call-attempts call))
                                       (let ((shanks-rules--tracing attempt)) (funcall try)))))
                        (setf (shanks-rules-attempt-result attempt) r
                              (shanks-rules-attempt-calls attempt)
                              (nreverse (shanks-rules-attempt-calls attempt)))
                        r)))))
      (setf (shanks-rules-call-result call) result
            (shanks-rules-call-attempts call) (nreverse (shanks-rules-call-attempts call)))
      result)))

(defun shanks-rules--show-call (call show-value)
  "CALL, from a trace, as text: the judgment with its arguments."
  (let* ((j (shanks-rules-call-judgment call))
         (modes (shanks-rules--get j :modes))
         (ins (shanks-rules-call-args call))
         (outs (and (consp (shanks-rules-call-result call)) (shanks-rules-call-result call)))
         (parts (mapcar (lambda (m)
                          (if (eq m 'in) (funcall show-value (pop ins))
                            (if outs (funcall show-value (pop outs)) "?")))
                        modes))
         (notation (shanks-rules--get j :notation)))
    (if notation (apply #'format notation parts)
      (format "%s %s" j (string-join parts " ")))))

(defun shanks-rules-format-trace (trace &optional show-value depth)
  "TRACE, from `shanks-rules-trace', as text that explains its result.
Each judgment called is shown with ✓ or ✗; under a failed one, each
rule whose conclusion fit, with its premises and the judgments they
called.  SHOW-VALUE prints an argument (by default as a rule pattern).
DEPTH limits how deep it goes (by default 8)."
  (let ((show (or show-value #'shanks-rules--show-pattern))
        (lines nil))
    (cl-labels
        ((out (indent fmt &rest args)
           (push (concat (make-string indent ?\s) (apply #'format fmt args)) lines))
         (call (c indent depth)
           (let ((ok (shanks-rules-call-result c)))
             (out indent "%s %s" (if ok "✓" "✗") (shanks-rules--show-call c show))
             (unless (or ok (<= depth 0))
               (let ((fitting (cl-remove-if-not #'shanks-rules-attempt-matched
                                                (shanks-rules-call-attempts c))))
                 (if (null fitting)
                     (out (+ indent 4) "no rule's conclusion fits these")
                   (dolist (a fitting)
                     (out (+ indent 4) "rule %s:" (shanks-rules-attempt-rule a))
                     (let ((rule (assq (shanks-rules-attempt-rule a)
                                       (get (shanks-rules-call-judgment c) 'shanks-rules))))
                       (when rule
                         (dolist (l (split-string (string-trim-right (shanks-rules-format-rule rule)) "\n"))
                           (out (+ indent 8) "%s" l))))
                     (if (shanks-rules-attempt-calls a)
                         (dolist (sub (shanks-rules-attempt-calls a))
                           (call sub (+ indent 8) (1- depth)))
                       (out (+ indent 8) "(a side condition fails)")))))))))
      (dolist (c (shanks-rules-attempt-calls trace))
        (call c 0 (or depth 8))))
    (string-join (nreverse lines) "\n")))

(defun shanks-rules-format-explanation (trace context &optional show-value)
  "Explain a failure: CONTEXT, as an `expect' premise reports it (the
judgment, rule, premise and its metavariables' values), and TRACE, of
the judgments that premise asked (`shanks-rules-format-trace').
Either may be nil.  SHOW-VALUE prints values."
  (let* ((show (or show-value #'shanks-rules--show-pattern))
         (calls (and trace (shanks-rules-attempt-calls trace)))
         (parts nil))
    (when context
      (let* ((j (plist-get context :judgment))
             (rule (assq (plist-get context :rule) (get j 'shanks-rules))))
        (push (format "In rule %s of %s:" (plist-get context :rule)
                      (shanks-rules--show-judgment (cons j (shanks-rules--get j :form))))
              parts)
        (when rule
          (push (mapconcat (lambda (l) (concat "    " l))
                           (split-string (string-trim-right (shanks-rules-format-rule rule)) "\n")
                           "\n")
                parts))
        (push (format "this premise fails: %s"
                      (shanks-rules--show-premise (plist-get context :premise)))
              parts)
        (let ((bindings (plist-get context :bindings)))
          (when bindings
            (push (concat "where "
                          (mapconcat (lambda (b) (format "%s = %s" (car b) (funcall show (cdr b))))
                                     bindings ", "))
                  parts)))))
    (when calls
      (push (if context (concat "because:\n" (shanks-rules-format-trace trace show))
              (shanks-rules-format-trace trace show))
            parts))
    (string-join (nreverse parts) "\n")))

;;; Showing rules

(defvar shanks-rules-show-functions nil
  "Alist of a pattern's head symbol to a function that shows such a
pattern, given the pattern and a function to show its parts.")

(defun shanks-rules-set-notation (head function)
  "Show patterns (HEAD ...) with FUNCTION, given the pattern and a
function to show its parts."
  (setf (alist-get head shanks-rules-show-functions) function))

(defun shanks-rules--show-pattern (p)
  (shanks-case p
    ('nil "·")
    ('_ "_")
    ((:pred symbolp) (symbol-name p))
    ((or . ps) (mapconcat #'shanks-rules--show-pattern ps "|"))
    ((@ x q) (format "%s@%s" x (shanks-rules--show-pattern q)))
    ((:list head . _) :if (assq head shanks-rules-show-functions)
     (condition-case nil
         (funcall (cdr (assq (car p) shanks-rules-show-functions)) p #'shanks-rules--show-pattern)
       (error (format "%S" p))))
    ((:pred consp)
     (let ((items nil) (q p))
       (while (consp q) (push (car q) items) (setq q (cdr q)))
       (if q
           ;; A dotted pattern, such as a pair (κ . ε).
           (format "⟨%s, %s⟩" (mapconcat #'shanks-rules--show-pattern (nreverse items) ", ")
                   (shanks-rules--show-pattern q))
         (format "(%s)" (mapconcat #'shanks-rules--show-pattern (nreverse items) " ")))))
    (_ (format "%S" p))))

(defun shanks-rules--show-expr (e)
  "E as mathematics, roughly: (f a b) as f(a, b)."
  (shanks-case e
    ;; A constant with a symbol for a name, such as (?) or (⊥): the name.
    ((:list f) :if (and (symbolp f) (not (string-match-p "[[:alpha:]]" (symbol-name f))))
     ;; ⁇ stands for ?, which a rules file can't spell.
     (if (eq f '⁇) "?" (symbol-name f)))
    ('nil "·")
    (((quote) x) (if (consp x)
                     (format "{%s}" (mapconcat #'shanks-rules--show-expr x ", "))
                   (shanks-rules--show-expr x)))
    ((function f) (shanks-rules--show-expr f))
    ;; A judgment's one output: the judgment as a function, f(a, b).
    ((car (:list j . args)) :if (and (symbolp j) (assq j shanks-rules-judgments))
     (shanks-rules--show-expr (cons j args)))
    ;; The program's primitives: params(m), kind(e), method.
    (((method-part entity-part node-part local-part) x ((quote) part))
     (format "%s(%s)" part (shanks-rules--show-expr x)))
    ((context ((quote) key)) (symbol-name key))
    ((gamma ((quote) key)) (format "Γ.%s" key))
    (((eq eql equal =) a b)
     (format "%s = %s" (shanks-rules--show-expr a) (shanks-rules--show-expr b)))
    ((not ((eq eql equal =) a b))
     (format "%s ≠ %s" (shanks-rules--show-expr a) (shanks-rules--show-expr b)))
    ((null x) (format "%s = ·" (shanks-rules--show-expr x)))
    ((not (null x)) (format "%s ≠ ·" (shanks-rules--show-expr x)))
    ((not x) (let ((shown (shanks-rules--show-expr x)))
               ;; ¬ binds tightly: a compound operand needs parentheses.
               (if (memq (car-safe x) '(and or)) (format "¬(%s)" shown) (format "¬%s" shown))))
    ((and . xs) (mapconcat #'shanks-rules--show-expr xs " ∧ "))
    (((< > <= >=)@op a b)
     (format "%s %s %s" (shanks-rules--show-expr a)
             (shanks-case op ('<= "≤") ('>= "≥") (_ op))
             (shanks-rules--show-expr b)))
    ((:list (:or '< '<=) a b c) :if (memq (car e) '(< <=))
     (let ((op (if (eq (car e) '<=) "≤" "<")))
       (format "%s %s %s %s %s" (shanks-rules--show-expr a) op (shanks-rules--show-expr b)
               op (shanks-rules--show-expr c))))
    ((when c x) (format "if %s then %s" (shanks-rules--show-expr c) (shanks-rules--show-expr x)))
    ((length x) (format "|%s|" (shanks-rules--show-expr x)))
    ((or . xs) (format "(%s)" (mapconcat #'shanks-rules--show-expr xs " ∨ ")))
    (((memq memql member) x set)
     (format "%s ∈ %s" (shanks-rules--show-expr x) (shanks-rules--show-expr set)))
    ((cond . clauses)
     (format "(%s)" (mapconcat (lambda (c) (if (eq (car c) t) (format "else %s" (shanks-rules--show-expr (cadr c)))
                                             (format "%s if %s" (shanks-rules--show-expr (cadr c)) (shanks-rules--show-expr (car c)))))
                               clauses ", ")))
    ((if c a b) (format "(%s if %s, else %s)" (shanks-rules--show-expr a)
                            (shanks-rules--show-expr c) (shanks-rules--show-expr b)))
    ((:pred stringp) e)
    ((:pred symbolp) (symbol-name e))
    ((:list f . args)
     (format "%s(%s)" (if (symbolp f) f (shanks-rules--show-expr f))
             (mapconcat #'shanks-rules--show-expr args ", ")))
    (_ (format "%S" e))))

(defun shanks-rules--show-judgment (form &optional premise)
  "FORM, a judgment, as text.  For a PREMISE, its `in' positions are
expressions; otherwise all positions are patterns."
  (let* ((j (car form))
         (notation (shanks-rules--get j :notation))
         (modes (shanks-rules--get j :modes))
         (parts (cl-loop for x in (cdr form) for m in modes
                         collect (if (and premise (eq m 'in) (consp x))
                                     (shanks-rules--show-expr x)
                                   (let ((s (shanks-rules--show-pattern x)))
                                     (if (and (eq m 'out) (consp x) (not premise))
                                         (let ((e (shanks-rules--show-expr x)))
                                           (if (or (string-prefix-p "(" e)
                                                   (not (string-match-p "[ ,]" e)))
                                               e
                                             (format "(%s)" e)))
                                       s))))))
    (if notation (apply #'format notation parts)
      (format "%s %s" j (string-join parts " ")))))

(defun shanks-rules--show-premise (p)
  (shanks-case (car-safe p)
    ((:or 'if 'when) (shanks-rules--show-expr (cadr p)))
    ('expect (shanks-rules--show-premise (nth 1 p)))
    ('do (mapconcat #'shanks-rules--show-expr (cdr p) ", "))
    ('≡ (format "%s = %s" (shanks-rules--show-pattern (nth 1 p)) (shanks-rules--show-expr (nth 2 p))))
    ('¬ (format "¬(%s)" (mapconcat #'shanks-rules--show-premise (cdr p) ", ")))
    ((:or '∀ '∃)
     (shanks-let (((:case (:list q var '∈ list . body)) p))
       (format "%s%s ∈ %s. %s" q var (shanks-rules--show-expr list)
               (mapconcat #'shanks-rules--show-premise body ", "))))
    ('with
     (format "with %s: %s"
             (mapconcat (lambda (b) (format "Γ.%s = %s" (car b) (shanks-rules--show-expr (cadr b)))) (nth 2 p) ", ")
             (mapconcat #'shanks-rules--show-premise (nthcdr 3 p) ", ")))
    (_ (shanks-rules--show-judgment p t))))

(defun shanks-rules--fill (items width)
  "ITEMS, strings, in lines no wider than WIDTH where possible, four
spaces between them."
  (let ((lines nil) (line nil))
    (dolist (item items)
      (if (and line (> (+ (length line) 4 (length item)) width))
          (progn (push line lines) (setq line item))
        (setq line (if line (concat line "    " item) item))))
    (when line (push line lines))
    (nreverse lines)))

(defun shanks-rules-format-rule (rule)
  "RULE as text: premises (in rows, if they don't fit in one), a line,
the conclusion, and its name."
  (shanks-let* (((name premises conclusion) (shanks-rules--split rule))
               (top (shanks-rules--fill (mapcar #'shanks-rules--show-premise premises) 76))
               (bottom (shanks-rules--show-judgment conclusion))
               (width (apply #'max (length bottom) 3 (mapcar #'length top))))
    (concat (mapconcat (lambda (l) (concat l "\n")) top "")
            (make-string width ?─) "  " (symbol-name name) "\n"
            bottom "\n")))

(defun shanks-rules-format (judgment)
  "All of JUDGMENT's rules as text."
  (let ((doc (shanks-rules--get judgment :doc)))
    (concat (format "%s\n" (shanks-rules--show-judgment
                            (cons judgment
                                  (or (shanks-rules--get judgment :form)
                                      (cl-loop for m in (shanks-rules--get judgment :modes)
                                               for i from 1 collect (intern (format "%s%d" (if (eq m 'in) "a" "r") i)))))))
            (if doc (concat doc "\n") "")
            "\n"
            (mapconcat #'shanks-rules-format-rule (get judgment 'shanks-rules) "\n"))))

;;;###autoload
(defun shanks-rules-describe (judgment)
  "Show the rules of JUDGMENT."
  (interactive
   (list (intern (completing-read "Judgment: "
                                  (cl-remove-if-not (lambda (j) (get j 'shanks-rules))
                                                    (mapcar #'car shanks-rules-judgments))
                                  nil t))))
  (with-help-window "*Shanks rules*"
    (princ (shanks-rules-format judgment))))

(defun shanks-rules--latex-escape (s)
  (let ((s (replace-regexp-in-string "\\([#^_{}&%$]\\)" "\\\\\\1" s)))
    (replace-regexp-in-string "·" "\\\\cdot{}" s)))

(defun shanks-rules-latex (judgment)
  "JUDGMENT's rules as LaTeX, for mathpartir (and a Unicode engine)."
  (mapconcat
   (lambda (rule)
     (shanks-let (((name premises conclusion) (shanks-rules--split rule)))
       (format "\\inferrule*[right=\\textsc{%s}]\n  {%s}\n  {%s}\n"
               (shanks-rules--latex-escape (symbol-name name))
               (if premises
                   (mapconcat (lambda (p) (format "\\text{%s}" (shanks-rules--latex-escape
                                                                 (shanks-rules--show-premise p))))
                              premises " \\\\ ")
                 "~")
               (format "\\text{%s}" (shanks-rules--latex-escape (shanks-rules--show-judgment conclusion))))))
   (get judgment 'shanks-rules) "\n"))

(defun shanks-rules--html-escape (s)
  (replace-regexp-in-string
   "[<>&]" (lambda (c) (shanks-case c ("<" "&lt;") (">" "&gt;") ("&" "&amp;"))) s))

(defun shanks-rules-html (judgments &optional title intro description)
  "A web page showing the rules of JUDGMENTS, a list, in order.  A
string in the list starts a part with that title; the page begins with
a list of the parts.  An element (:html . TEXT) is HTML put in as it
is, such as a table.  TITLE heads it, and INTRO, some HTML, comes
before the rules.  DESCRIPTION, a sentence or two, is its summary for
search."
  (let ((title (or title "Rules"))
        (parts (cl-remove-if-not #'stringp judgments)))
    (concat
     "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">\n"
     "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
     "<title>" (shanks-rules--html-escape title) "</title>\n"
     (if description
         (format "<meta name=\"claude:search\" content=\"%s\">\n"
                 (replace-regexp-in-string "\"" "&quot;" (shanks-rules--html-escape description)))
       "")
     "<style>\n"
     ":root{color-scheme:light dark;--ink:light-dark(#1d1d1f,#f5f5f7);--muted:light-dark(#6e6e73,#a1a1a6);"
     "--rule:light-dark(#d2d2d7,#424245);--bg:light-dark(#fbfbfd,#161618);--accent:light-dark(#7a3e9d,#c79bff)}\n"
     ":root[data-theme=light]{color-scheme:light}:root[data-theme=dark]{color-scheme:dark}\n"
     "body{margin:0;background:var(--bg);color:var(--ink);font:16px/1.5 \"Iowan Old Style\",\"Palatino Linotype\",Palatino,Georgia,serif}\n"
     "main{max-width:980px;margin:0 auto;padding:48px 24px 96px}\n"
     "h1{font-size:2rem;margin:0 0 .5rem;font-weight:600}\n"
     "h2{font-size:1.6rem;margin:4.5rem 0 0;font-weight:600}\n"
     "h3{font-size:1.25rem;margin:3rem 0 .25rem;font-weight:600;border-bottom:1px solid var(--rule);padding-bottom:.35rem}\n"
     "h3 code{font-family:inherit;font-style:italic;font-weight:400;color:var(--accent)}\n"
     ".toc{margin:2rem 0 0;padding:1rem 1.4rem;border:1px solid var(--rule);border-radius:10px;max-width:70ch}\n"
     ".toc ol{margin:.4rem 0 0;padding-left:1.4rem}.toc a{color:var(--accent);text-decoration:none}\n"
     ".toc a:hover{text-decoration:underline}\n"
     ".doc{color:var(--muted);max-width:70ch;margin:.5rem 0 1.25rem}\n"
     ".rules{display:flex;flex-wrap:wrap;gap:28px 44px;align-items:flex-end}\n"
     ".rule{display:inline-grid;grid-template-columns:auto auto;align-items:center;column-gap:.6em}\n"
     ".frac{display:inline-flex;flex-direction:column;align-items:center;font-style:italic}\n"
     ".prem{display:flex;gap:1.4em;padding:0 .4em .15em;flex-wrap:wrap;justify-content:center}\n"
     ".bar{align-self:stretch;border-top:1.2px solid var(--ink)}\n"
     ".concl{padding:.15em .4em 0}\n"
     ".name{font:600 .72rem/1 ui-sans-serif,system-ui,sans-serif;letter-spacing:.04em;color:var(--muted);font-variant:small-caps}\n"
     ".intro{max-width:70ch}\n"
     "table.facts{border-collapse:collapse;margin:1rem 0 .5rem;font-variant-numeric:tabular-nums}\n"
     "table.facts th,table.facts td{border:1px solid var(--rule);padding:.45em .9em;text-align:center;vertical-align:middle}\n"
     "table.facts th{font:600 .8rem/1.3 ui-sans-serif,system-ui,sans-serif;color:var(--muted)}\n"
     "table.facts td.cap{font-style:italic;font-size:1.15rem}\n"
     "table.facts td.cap small{display:block;font:.72rem/1.3 ui-sans-serif,system-ui,sans-serif;color:var(--muted);font-style:normal}\n"
     "table.facts td.empty{background:light-dark(#f2f2f5,#1f1f22)}\n"
     "</style></head><body><main>\n"
     "<h1>" (shanks-rules--html-escape title) "</h1>\n"
     (or intro "")
     (if parts
         (concat "<nav class=\"toc\"><strong>Contents</strong><ol>"
                 (mapconcat (lambda (p)
                              (format "<li><a href=\"#part-%d\">%s</a></li>"
                                      (1+ (cl-position p parts :test #'eq))
                                      (shanks-rules--html-escape p)))
                            parts "")
                 "</ol></nav>\n")
       "")
     (mapconcat
      (lambda (j)
        (cond
         ((eq (car-safe j) :html) (cdr j))
         ((stringp j)
            (format "<h2 id=\"part-%d\">%s</h2>\n"
                    (1+ (cl-position j parts :test #'eq)) (shanks-rules--html-escape j)))
         (t
        (let ((doc (shanks-rules--get j :doc)))
          (concat
           "<section><h3><code>"
           (shanks-rules--html-escape
            (shanks-rules--show-judgment
             (cons j (or (shanks-rules--get j :form)
                         (cl-loop for m in (shanks-rules--get j :modes) for i from 1
                                  collect (intern (format "%s%d" (if (eq m 'in) "a" "r") i)))))))
           "</code></h3>\n"
           (if doc (concat "<p class=\"doc\">" (shanks-rules--html-escape doc) "</p>\n") "")
           "<div class=\"rules\">\n"
           (mapconcat
            (lambda (rule)
              (shanks-let (((name premises conclusion) (shanks-rules--split rule)))
                (concat "<div class=\"rule\"><div class=\"frac\"><div class=\"prem\">"
                        (mapconcat (lambda (p) (concat "<span>" (shanks-rules--html-escape
                                                                 (shanks-rules--show-premise p))
                                                       "</span>"))
                                   premises "")
                        "</div><div class=\"bar\"></div><div class=\"concl\">"
                        (shanks-rules--html-escape (shanks-rules--show-judgment conclusion))
                        "</div></div><span class=\"name\">"
                        (shanks-rules--html-escape (symbol-name name))
                        "</span></div>\n")))
            (get j 'shanks-rules) "")
           "</div></section>\n")))))
      judgments "")
     "</main></body></html>\n")))

;;; Rules from a file

;; A checker's rules may be kept in a file of their own, in a form that
;; doesn't depend on Lisp (see pony-0.78.2.rules, whose header
;; describes it), and compiled from there: `shanks-rules-include'
;; reads the file when the code that includes it is compiled, and turns
;; each judgment into `shanks-defjudgment' and `shanks-defrules' forms,
;; putting back the Lisp the file's expression vocabulary stands for.

(defconst shanks-rules-vocabulary
  '((not . not) (and . and) (or . or) (if . if) (begin . progn)
    (eqv? . eql) (equal? . equal) (memv . memql) (member . member)
    (cond . cond)
    (first . car) (rest . cdr) (second . cadr) (nth . nth) (head . car-safe)
    (length . length) (null? . null) (list . list) (cons . cons) (append . append)
    (map . mapcar) (remove . cl-remove-if) (fn . lambda) (function . function)
    (filter . cl-remove-if-not) (any . cl-some) (every . shanks-rules--all)
    (delete-duplicates . shanks-rules--delete-dups) (concatenate . shanks-rules--append-all)
    (zip . shanks-rules--zip)
    (< . <) (<= . <=) (> . >) (= . =) (dec . 1-) (inc . 1+) (reverse . reverse) (float? . floatp)
    (symbol? . symbolp) (pair? . consp) (fail . error) (quote . quote)
    (symbol->string . symbol-name) (string->symbol . intern)
    (string-prefix? . string-prefix-p) (string-downcase . downcase)
    (string-split . shanks-rules--string-split) (string-join . shanks-rules--string-join)
    (string->number . shanks-rules--string->number))
  "The expression vocabulary of a rules file, and the Lisp for each.")

(defun shanks-rules--all (f l) (and (cl-every f l) t))
(defun shanks-rules--delete-dups (l) (delete-dups (copy-sequence l)))
(defun shanks-rules--append-all (ls) (apply #'append ls))
(defun shanks-rules--zip (a b) (cl-mapcar #'cons a b))
(defun shanks-rules--string-split (s sep) (split-string s (regexp-quote sep)))
(defun shanks-rules--string-join (l sep) (mapconcat #'identity l sep))
(defun shanks-rules--string->number (s)
  (and (string-match-p "\\`[0-9]+\\'" s) (string-to-number s)))

(defvar shanks-rules-tables nil
  "The tables of the rules files included: alist from name to a plist
with :doc, :columns and :rows (each row its values).")

(defvar shanks-rules-operations nil
  "The operations of the rules files included: alist from name to the
Lisp function that is it.")

(defvar shanks-rules--naming nil
  "While including a rules file: how to name things (see
`shanks-rules-include').")

(defun shanks-rules--name (kind name)
  "The Lisp symbol for the KIND (judgment, call, operation or table)
called NAME in a rules file, by the naming given to
`shanks-rules-include': an exception it lists, or its format."
  (let* ((exceptions (plist-get shanks-rules--naming
                                (pcase kind ('judgment :judgments) ('call :calls) ('value-call :value-calls)
                                       ('operation :operations) ('table :tables))))
         (format (plist-get shanks-rules--naming
                            (pcase kind ('judgment :judgment) ((or 'call 'value-call) nil)
                                   ('operation :operation) ('table :table)))))
    (or (cdr (assq name exceptions))
        (and format (intern (format format name))))))

(defun shanks-rules--from-table (table)
  "The Lisp forms for TABLE, a (table ...) form of a rules file: a
constant, named by the include's naming, and its entry in
`shanks-rules-tables'."
  (let* ((name (nth 1 table))
         (doc (car (shanks-rules--part table 'doc)))
         (columns (shanks-rules--part table 'columns))
         (rows (cl-loop for r in (cddr table) when (eq (car-safe r) 'row) collect (cdr r)))
         (constant (shanks-rules--name 'table name)))
    (dolist (r rows)
      (let ((rest (string-suffix-p "..." (symbol-name (car (last columns))))))
        (unless (if rest (>= (length r) (1- (length columns))) (= (length r) (length columns)))
          (error "Rules file: a row of table %s has the wrong number of values: %S" name r))))
    `(,@(and constant `((defconst ,constant ',rows ,doc)))
      (setf (alist-get ',name shanks-rules-tables)
            '(:doc ,doc :columns ,columns :rows ,rows)))))

;;; Format 4: abbreviations, read by writing them out as format 3

(defconst shanks-rules--format4-words
  '(= ≠ ∈ ∉ eq? memq case find builtin Δ dom)
  "The vocabulary words format 4 adds, which reading it writes out.")

(defconst shanks-rules--format4-binders '(find filter remove map any every)
  "The words with format 4's binder form, (W X ∈ L E).")

(defconst shanks-rules--format4-name-args
  '((Γ 0) (set-Γ 0) (context 0) (table-rows 0) (note 0) (builtin 0)
    (entity-part 1) (method-part 1) (local-part 1) (node-part 1))
  "Operations that take a name, not a value, at the argument index given.")

(defvar shanks-rules--down-judgments nil
  "While writing out format 4, judgment names to their number of outputs
and the indices of their output positions.")
(defvar shanks-rules--down-tables nil
  "While writing out format 4, table names to (KEYS OUTPUTS REST): the
number of key columns, of output columns, and whether the last takes
the rest of the row.")
(defvar shanks-rules--down-counter 0)

(defun shanks-rules--down-fresh ()
  (intern (format "υ%d₄" (cl-incf shanks-rules--down-counter))))

(defun shanks-rules--down-signature (form)
  "The signature (NAME IN... [→ OUT...]) of the judgment FORM."
  (let ((rest (cdr (memq 'judgment form))))
    (if (symbolp (car rest)) (cadr rest) (car rest))))

(defun shanks-rules--down-subst (e alist)
  "E with the free names in ALIST replaced, minding quotes and binders."
  (cond
   ((symbolp e) (let ((a (assq e alist))) (if a (cdr a) e)))
   ((atom e) e)
   ((eq (car e) 'quote) e)
   ((eq (car e) 'fn)
    (let ((alist (cl-remove-if (lambda (a) (memq (car a) (nth 1 e))) alist)))
      (list 'fn (nth 1 e) (shanks-rules--down-subst (nth 2 e) alist))))
   ((and (memq (car e) shanks-rules--format4-binders) (= (length e) 5) (eq (nth 2 e) '∈))
    (let* ((names (shanks-rules--down-pattern-names (nth 1 e)))
           (inner (cl-remove-if (lambda (a) (memq (car a) names)) alist)))
      (list (car e) (nth 1 e) '∈ (shanks-rules--down-subst (nth 3 e) alist)
            (shanks-rules--down-subst (nth 4 e) inner))))
   (t (let ((out nil) (x e))
        (while (consp x) (push (shanks-rules--down-subst (car x) alist) out) (setq x (cdr x)))
        (nconc (nreverse out) (and x (shanks-rules--down-subst x alist)))))))

(defun shanks-rules--down-pattern-names (p)
  (cond ((null p) nil) ((symbolp p) (and (not (eq p '_)) (list p)))
        ((consp p) (append (shanks-rules--down-pattern-names (car p))
                           (shanks-rules--down-pattern-names (cdr p))))))

(defun shanks-rules--down-accessors (p var)
  "For the binder pattern P taking apart VAR, each name's accessor."
  (let ((out nil) (i 0) (path var))
    (while (consp p)
      (let ((x (car p)))
        (when (and (symbolp x) x (not (eq x '_)))
          (push (cons x (pcase i (0 `(first ,var)) (1 `(second ,var)) (_ `(nth ,i ,var)))) out)))
      (setq p (cdr p) i (1+ i) path `(rest ,path)))
    (when (and p (symbolp p) (not (eq p '_)))
      (push (cons p path) out))
    out))

(defun shanks-rules--down-binder (e)
  "The binder form E, (W PATTERN ∈ L BODY), as format 3 writes it."
  (let* ((w (car e)) (pat (nth 1 e)) (l (shanks-rules--down-expr (nth 3 e)))
         (var (if (symbolp pat) pat (shanks-rules--down-fresh)))
         (body (shanks-rules--down-expr
                (if (symbolp pat) (nth 4 e)
                  (shanks-rules--down-subst (nth 4 e) (shanks-rules--down-accessors pat var)))))
         (f `(fn (,var) ,body)))
    (if (eq w 'find) `(first (filter ,f ,l)) (list w f l))))

(defun shanks-rules--down-table-call (name args)
  "A call (NAME ARGS...) of a table, as a search of its rows."
  (pcase-let* ((`(,keys ,outs ,rest) (cdr (assq name shanks-rules--down-tables)))
               (var (shanks-rules--down-fresh))
               (row `(first (filter (fn (,var) (and ,@(cl-loop for a in args for i from 0
                                                                 collect `(equal? (nth ,i ,var) ,a))))
                                    (table-rows ',name)))))
    (ignore keys)
    (cond ((= outs 0) `(if ,row t nil))
          ((and (= outs 1) rest) (let ((x row)) (dotimes (_ (length args)) (setq x `(rest ,x))) x))
          ((= outs 1) `(nth ,(length args) ,row))
          (t `(if ,row
                  (list ,@(cl-loop for k below outs
                                   collect (if (and rest (= k (1- outs)))
                                               (let ((x row)) (dotimes (_ (+ (length args) k)) (setq x `(rest ,x))) x)
                                             `(nth ,(+ (length args) k) ,row))))
                nil)))))

(defun shanks-rules--down-expr (e)
  "The format 4 expression E as format 3 writes it."
  (if (atom e) e
    (shanks-rules--down-check-call e)
    (let* ((h (car e)) (args (cdr e))
           (name-at (cadr (assq h shanks-rules--format4-name-args)))
           (args (if name-at
                     (cl-loop for a in args for i from 0
                              collect (if (= i name-at)
                                          (if (symbolp a) (list 'quote a)
                                            (error "Rules file: %s's argument %S isn't a name" h a))
                                        a))
                   args))
           (sub (lambda (x) (shanks-rules--down-expr x))))
      (cond
       ((eq h 'quote) e)
       ((eq h 'function) e)
       ((eq h 'fn) (list 'fn (nth 1 e) (funcall sub (nth 2 e))))
       ((and (memq h shanks-rules--format4-binders) (= (length e) 5) (eq (nth 2 e) '∈))
        (shanks-rules--down-binder e))
       ((eq h '=) `(equal? ,@(mapcar sub args)))
       ((eq h '≠) `(not (equal? ,@(mapcar sub args))))
       ((eq h '∈) `(if (member ,@(mapcar sub args)) t nil))
       ((eq h '∉) `(not (member ,@(mapcar sub args))))
       ((eq h 'eq?) `(eqv? ,@(mapcar sub args)))
       ((eq h 'memq) `(memv ,@(mapcar sub args)))
       ((eq h 'case)
        (let ((x (funcall sub (car args))))
          `(cond ,@(mapcar (lambda (c)
                             (if (eq (car c) 'else) `(else ,(funcall sub (cadr c)))
                               `((member ,x ',(car c)) ,(funcall sub (cadr c)))))
                           (cdr args)))))
       ((eq h 'cond)
        `(cond ,@(mapcar (lambda (c) (mapcar sub c)) args)))
       ((eq h 'Γ)
        (if (cdr args)
            (let ((var (shanks-rules--down-fresh)) (part (cadr (car args))))
              `(first (filter (fn (,var) (equal? ,(if (eq part 'env) `(local-part ,var 'name) `(first ,var))
                                                 ,(funcall sub (cadr args))))
                              (gamma ',part))))
          `(gamma ,(car args))))
       ((eq h 'set-Γ) `(set-gamma ,(car args) ,(funcall sub (cadr args))))
       ((eq h 'Δ)
        (let ((var (shanks-rules--down-fresh)))
          `(rest (first (filter (fn (,var) (equal? (first ,var) ,(funcall sub (car args))))
                                (gamma 'tparams))))))
       ((eq h 'dom) '(map (function first) (gamma 'tparams)))
       ((eq h 'builtin)
        (let ((n (cadr (car args))))
          `(if (entity ',n) '(nom ,n nil val nil) '(unknown))))
       ((assq h shanks-rules--down-tables)
        (shanks-rules--down-table-call h (mapcar sub args)))
       ((assq h shanks-rules--down-judgments)
        (let* ((info (cdr (assq h shanks-rules--down-judgments)))
               (call (cons h (mapcar sub args))))
          (if (= (car info) 1) `(first ,call) call)))
       (t (cons h (mapcar sub args)))))))

(defun shanks-rules--down-premise (p)
  "The format 4 premise P as format 3 writes it."
  (let ((h (car-safe p)) (sub #'shanks-rules--down-expr))
    (cond
     ((eq h 'when) (if (cddr p) `(when (and ,@(mapcar sub (cdr p)))) `(when ,(funcall sub (cadr p)))))
     ((eq h 'if) `(if ,(funcall sub (cadr p))))
     ((eq h 'unless) `(if (not ,(funcall sub (cadr p)))))
     ((eq h '≡) `(≡ ,(nth 1 p) ,(funcall sub (nth 2 p))))
     ((eq h '¬) (cons '¬ (mapcar #'shanks-rules--down-premise (cdr p))))
     ((memq h '(∀ ∃)) `(,h ,(nth 1 p) ∈ ,(funcall sub (nth 3 p))
                         ,@(mapcar #'shanks-rules--down-premise (nthcdr 4 p))))
     ((eq h 'do) (cons 'do (mapcar sub (cdr p))))
     ((eq h 'with) `(with ,(mapcar (lambda (b) (list (car b) (funcall sub (cadr b)))) (cadr p))
                          ,@(mapcar #'shanks-rules--down-premise (cddr p))))
     ((eq h 'expect) `(expect ,(shanks-rules--down-premise (nth 1 p)) ,(nth 2 p)
                              ,@(mapcar sub (nthcdr 3 p))))
     ((shanks-rules--line-symbol-p p) p)
     ((assq h shanks-rules--down-judgments)
      (let ((outs (cddr (assq h shanks-rules--down-judgments))))
        (cons h (cl-loop for a in (cdr p) for i from 0
                         collect (if (memq i outs) a (funcall sub a))))))
     (t (error "Rules file: a premise %S of format 4 I can't read" p)))))

(defun shanks-rules--down-conclusion (c)
  (let ((outs (cddr (assq (car c) shanks-rules--down-judgments))))
    (cons (car c) (cl-loop for a in (cdr c) for i from 0
                           collect (if (memq i outs) (shanks-rules--down-expr a) a)))))

(defun shanks-rules--down-rule (r)
  (let* ((body (nthcdr 2 r)) (concl (car (last body))) (prems (butlast body)))
    `(rule ,(nth 1 r) ,@(mapcar (lambda (p) (if (shanks-rules--source-part-p p) p
                                              (shanks-rules--down-premise p)))
                                prems)
           ,(shanks-rules--down-conclusion concl))))

(defvar shanks-rules--down-templates nil
  "While writing out format 4, each vocabulary word with its templates.")

(defun shanks-rules--template-var-p (x)
  "Whether the symbol X in a vocabulary template stands for an argument:
capital Latin letters, then perhaps digits, primes or subscripts."
  (and (symbolp x)
       (let ((case-fold-search nil))
         (string-match-p "\\`[A-Z]+[0-9′₀-₉ᵢⱼ]*\\'" (symbol-name x)))))

(defun shanks-rules--template-match-p (tpl x)
  "Whether X has the shape of the vocabulary template TPL: an argument
symbol matches anything, `...' after an item any number of such items,
a list a list whose parts match, and any other symbol itself."
  (cond
   ((shanks-rules--template-var-p tpl) t)
   ((symbolp tpl) (eq tpl x))
   ((consp tpl)
    (and (listp x)
         (let ((ts tpl) (xs x) (ok t))
           (while (and ok ts)
             (if (eq (cadr ts) '...)
                 (progn
                   (while (and (consp xs)
                               (not (and (cddr ts) (null (nthcdr (length (cddr ts)) xs))))
                               (shanks-rules--template-match-p (car ts) (car xs)))
                     (setq xs (cdr xs)))
                   (setq ts (cddr ts)))
               (if (and (consp xs) (shanks-rules--template-match-p (car ts) (car xs)))
                   (setq ts (cdr ts) xs (cdr xs))
                 (setq ok nil))))
           (and ok (null xs)))))
   (t (equal tpl x))))

(defun shanks-rules--down-vocabulary (entries)
  "The format 4 vocabulary ENTRIES, ((TEMPLATE) DESCRIPTION) each, as
format 3's (NAME ARITY DESCRIPTION): the binder words with the arity of
their function form, which is what writing them out leaves."
  (let ((words nil))
    (dolist (e entries)
      (unless (and (consp (car e)) (symbolp (caar e)) (stringp (cadr e)))
        (error "Rules file: a format 4 vocabulary entry is ((WORD ARG...) DESCRIPTION), not %S" e))
      (let ((cell (assq (caar e) words)))
        (if cell (setcdr cell (append (cdr cell) (list e)))
          (push (list (caar e) e) words))))
    (cl-loop for (w . es) in (nreverse words)
             unless (memq w (remq '= shanks-rules--format4-words))
             collect
             (let* ((ns (mapcar (lambda (e) (length (cdar e))) es))
                    (arity (cond ((memq w shanks-rules--format4-binders) 2)
                                 ((cl-some (lambda (e) (memq '... (car e))) es) 'n)
                                 ((cdr (delete-dups (copy-sequence ns)))
                                  (list (apply #'min ns) (apply #'max ns)))
                                 (t (car ns)))))
               (list w arity
                     (mapconcat (lambda (e) (format "%S: %s" (car e) (cadr e))) es "; "))))))

(defun shanks-rules--down-check-call (e)
  "Signal an error unless E, a call of a vocabulary word, fits one of
the word's templates."
  (let ((ts (cdr (assq (car e) shanks-rules--down-templates))))
    (when (and ts (not (cl-some (lambda (tp) (shanks-rules--template-match-p tp e)) ts)))
      (error "Rules file: %S fits none of %s's forms: %s" e (car e)
             (mapconcat (lambda (tp) (format "%S" tp)) ts ", ")))))

(defun shanks-rules-format4-down (forms)
  "FORMS, read from a rules file of format 4, as format 3 writes them:
each abbreviation written out (rules-format-4.md)."
  (let ((shanks-rules--down-counter 0)
        (shanks-rules--down-templates
         (let (ts)
           (dolist (e (cdr (assq 'vocabulary forms)) (nreverse ts))
             (when (consp (car-safe e))
               (let ((cell (assq (caar e) ts)))
                 (if cell (setcdr cell (append (cdr cell) (list (car e))))
                   (push (list (caar e) (car e)) ts)))))))
        (shanks-rules--down-judgments
         (cl-loop for f in forms
                  when (and (consp f) (memq 'judgment f))
                  collect (let* ((sig (shanks-rules--down-signature f))
                                 (ins (cl-position '→ sig))
                                 (n (if ins (- (length sig) ins 1) 0)))
                            (cons (car sig)
                                  (cons n (and ins (number-sequence (1- ins) (+ ins n -2))))))))
        (shanks-rules--down-tables
         (cl-loop for f in forms
                  when (eq (car-safe f) 'table)
                  collect (let* ((cols (nth 3 f)) (k (cl-position '→ cols))
                                 (outs (if k (nthcdr (1+ k) cols) nil))
                                 (last-col (car (last outs))))
                            (list (nth 1 f) (or k (length cols)) (length outs)
                                  (and last-col (string-suffix-p "..." (symbol-name last-col))))))))
    (mapcar
     (lambda (f)
       (pcase (car-safe f)
         ('format '(format 3))
         ('vocabulary
          (append (list 'vocabulary)
                  (shanks-rules--down-vocabulary (cdr f))
                  (cl-loop for (w d) in '((equal? "structural equality") (member "membership, by equal?")
                                          (eqv? "identity, or equal symbols and numbers")
                                          (memv "membership, by eqv?"))
                           unless (assq w (cdr f)) collect (list w 2 d))))
         ('table (cl-list* 'table (nth 1 f) (nth 2 f) (remq '→ (nth 3 f)) (nthcdr 4 f)))
         ('operation
          (let* ((name (nth 1 f))
                 (rest (if (symbolp (nth 2 f)) (nthcdr 3 f) (nthcdr 2 f))))
            (setq name (pcase name ('Γ 'gamma) ('set-Γ 'set-gamma) (_ name)))
            ;; (Γ PART KEY) is written out, so gamma itself takes the part only.
            (when (eq name 'gamma)
              (setq rest (mapcar (lambda (x) (if (eq (car-safe x) 'arity) '(arity 1 1) x)) rest)))
            (cl-list* 'operation name rest)))
         (_ (if (and (consp f) (memq 'judgment f))
                (mapcar (lambda (x) (if (eq (car-safe x) 'rule) (shanks-rules--down-rule x) x)) f)
              f))))
     forms)))

(defun shanks-rules--name-first (rule)
  "RULE with its name first.  A rule may name itself after its line,
\(rule PREMISE... ─── NAME CONCLUSION) or (rule ─── NAME CONCLUSION),
as Redex does; it is then (rule NAME PREMISE... ─── CONCLUSION) or
\(rule NAME CONCLUSION).  A rule with its name first is as it is."
  (if (and (symbolp (nth 1 rule)) (not (shanks-rules--line-symbol-p (nth 1 rule))))
      rule
    (let ((k (cl-position-if #'shanks-rules--line-symbol-p rule)))
      (if (not (and k (symbolp (nth (1+ k) rule))))
          rule                          ; no line: `shanks-rules--rule-parts' says so
        (let ((above (cl-subseq rule 1 k)) (name (nth (1+ k) rule)) (below (nthcdr (+ k 2) rule)))
          (if (cl-notevery #'shanks-rules--source-part-p above)
              `(rule ,name ,@above ─── ,@below)
            `(rule ,name ,@above ,@below)))))))

(defun shanks-rules--source-part-p (x)
  "Whether X is a rule's or judgment's (source KIND TEXT...): where it
comes from, as (source reverse-engineered \"ponyc:FILE:LINE\") or
\(source paper TEXT).  It means nothing to a checker."
  (eq (car-safe x) 'source))

(defun shanks-rules--name-rules-first (f)
  "The form F with each of its rules named first, if F is a judgment."
  (if (and (consp f) (memq 'judgment f))
      (mapcar (lambda (x) (if (eq (car-safe x) 'rule) (shanks-rules--name-first x) x)) f)
    f))

(defvar shanks-rules--written-expects (make-hash-table :test 'equal)
  "For explanations (spec/explanations-format-1.md): each rule's expect
premises as the rules file writes them, before format 4's abbreviations
are written out, from (JUDGMENT . RULE) to a list of (FORMAT . PREMISE),
in the rule's order, depth first.  Filled as a file is read.")

(defvar shanks-rules--written-assigned (make-hash-table :test 'eq)
  "Which written premise each expect, as compiled, was given: a rule may
be compiled more than once.")

(defun shanks-rules--expects-in (x)
  "The expect premises in X, depth first."
  (cond ((not (consp x)) nil)
        ((and (eq (car x) 'expect) (consp (cdr x))) (cons x (shanks-rules--expects-in (cddr x))))
        (t (append (shanks-rules--expects-in (car x)) (shanks-rules--expects-in (cdr x))))))

(defun shanks-rules--note-written-expects (forms)
  "Note the expect premises of FORMS' rules as written."
  (setq shanks-rules--written-expects (make-hash-table :test 'equal)
        shanks-rules--written-assigned (make-hash-table :test 'eq))
  (dolist (f forms)
    (let ((rest (cdr (memq 'judgment (and (consp f) f)))))
      (when (and rest (symbolp (car rest))) (setq rest (cdr rest)))
      (when (consp (car-safe rest))
        (dolist (r (cdr rest))
          (when (and (eq (car-safe r) 'rule) (symbolp (cadr r)))
            (puthash (cons (caar rest) (cadr r))
                     (mapcar (lambda (e) (cons (nth 2 e) (nth 1 e))) (shanks-rules--expects-in (cddr r)))
                     shanks-rules--written-expects)))))))

(defun shanks-rules--written-premise (judgment rule expect premise)
  "The premise of EXPECT, of RULE of JUDGMENT, as the file writes it;
else PREMISE, as it is after format 4's abbreviations are written out.
Of several expects with EXPECT's format in the rule, the next not yet
given out, as the rule's expects are compiled in order."
  (or (gethash expect shanks-rules--written-assigned)
      (let* ((format (nth 2 expect))
             (key (list judgment rule format))
             (k (gethash key shanks-rules--written-expects 0))
             (es (cl-remove-if-not (lambda (e) (equal (car e) format))
                                   (gethash (cons judgment rule) shanks-rules--written-expects)))
             (written (if (< k (length es)) (cdr (nth k es)) premise)))
        (puthash key (1+ k) shanks-rules--written-expects)
        (puthash expect written shanks-rules--written-assigned)
        written)))

(defun shanks-rules-read-file (file)
  "The forms in the rules FILE, with its judgments, tables and operations
in the form the rest of this file works on (see
`shanks-rules--normalize')."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8)) (insert-file-contents file))
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (setq forms (mapcar #'shanks-rules--name-rules-first (nreverse forms)))
      (shanks-rules--note-written-expects forms)
      (when (equal (cdr (assq 'format forms)) '(4))
        (setq forms (shanks-rules-format4-down forms)))
      (shanks-rules--normalize (mapcar #'shanks-rules--host-symbols forms)))))

(defun shanks-rules--align-table-text (form indent)
  "The table FORM, (table NAME DOC (COLUMN...) (VALUE...)...), as text
with its columns lined up, its lines after the first indented by INDENT."
  (let* ((rows (mapcar (lambda (r) (mapcar (lambda (c) (prin1-to-string (shanks-rules-file-symbols c))) r))
                       (nthcdr 3 form)))
         (fixed (1- (length (car rows))))
         (widths (cl-loop for k below fixed
                          collect (cl-loop for r in rows when (> (length r) (1+ k)) maximize (length (nth k r)))))
         (pad (make-string indent ?\s)))
    (concat "(table " (symbol-name (nth 1 form)) "\n" pad
            (shanks-rules--fill-doc (nth 2 form) indent)
            (mapconcat (lambda (r)
                         (concat "\n" pad "("
                                 (string-trim-right
                                  (mapconcat #'identity
                                             (cl-loop for c in r for k from 0
                                                      collect (if (and (< k fixed) (< k (1- (length r))))
                                                                  (concat c (make-string (- (nth k widths) (length c)) ?\s))
                                                                c))
                                             " "))
                                 ")"))
                       rows "")
            ")")))

(defun shanks-rules--doc-words (para)
  "The words of PARA, a sentence's end kept with the next word by its
two spaces, so that filling never breaks a line there."
  (let ((out nil) (join nil))
    (dolist (w (split-string para " "))
      (cond ((equal w "") (setq join t))
            ((and join out) (setcar out (concat (car out) "  " w)) (setq join nil))
            (t (push w out) (setq join nil))))
    (nreverse out)))

(defun shanks-rules--fill-doc (doc indent &optional width)
  "DOC as a string literal filled to WIDTH (72), its lines after the
first indented by INDENT and one more, under its first character."
  (let ((width (or width 72)) (lead (make-string (1+ indent) ?\s)) (paras nil))
    (dolist (para (split-string (shanks-rules--doc-text doc) "\n\n"))
      (let ((lines nil) (cur ""))
        (dolist (w (shanks-rules--doc-words para))
          (if (and (> (length cur) 0) (> (+ indent 1 (length cur) 1 (length w)) width))
              (progn (push cur lines) (setq cur w))
            (setq cur (if (equal cur "") w (concat cur " " w)))))
        (push cur lines)
        (push (mapconcat #'identity (nreverse lines) (concat "\n" lead)) paras)))
    (concat "\""
            (replace-regexp-in-string
             "\"" "\\\\\""
             (replace-regexp-in-string "\\\\" "\\\\\\\\"
                                       (mapconcat #'identity (nreverse paras) (concat "\n\n" lead))
                                       t t)
             t t)
            "\"")))

(defun shanks-rules-align-table ()
  "In a rules file, line up the columns of the table at point, or fill
the docstring at point, its later lines under its first character."
  (interactive)
  (let ((ppss (syntax-ppss)))
    (if (nth 3 ppss)
        (let* ((start (nth 8 ppss))
               (end (save-excursion (goto-char start) (forward-sexp) (point)))
               (doc (save-excursion (goto-char start) (read (current-buffer))))
               (indent (save-excursion (goto-char start) (current-column))))
          (delete-region start end)
          (save-excursion (goto-char start) (insert (shanks-rules--fill-doc doc indent))))
      (save-excursion
        (let ((start (progn (beginning-of-defun) (point))))
          (unless (looking-at "(table ") (user-error "Not in a table or a docstring"))
          (let* ((form (save-excursion (read (current-buffer))))
                 (end (save-excursion (forward-sexp) (point))))
            (delete-region start end)
            (insert (shanks-rules--align-table-text (shanks-rules--host-symbols form) 2))))))))

(defun shanks-rules--line-symbol-p (x)
  "Whether X is an inference rule's line: a symbol made of ─ alone, or
of three or more hyphens."
  (and (symbolp x) x (string-match-p "\\`\\(?:─+\\|-\\{3,\\}\\)\\'" (symbol-name x))))

(defun shanks-rules--rule-parts (rule)
  "RULE, (rule NAME [(source KIND TEXT...)...] [PREMISE... LINE]
CONCLUSION) as a rules file writes it, as (rule NAME (premises
PREMISE...) (conclusion CONCLUSION) [(sources (source KIND TEXT...)...)]),
with its sources if it has any."
  (let* ((name (nth 1 rule)) (body (nthcdr 2 rule))
         (sources (cl-loop while (shanks-rules--source-part-p (car body))
                           collect (pop body)))
         (sources (and sources `((sources ,@sources))))
         (lines (cl-count-if #'shanks-rules--line-symbol-p body))
         (n (length body)))
    (cond ((= n 0) (error "Rules file: rule %s has no conclusion" name))
          ((and (= n 1) (= lines 0))
           `(rule ,name (premises) (conclusion ,(car body)) ,@sources))
          ((and (>= n 3) (= lines 1) (shanks-rules--line-symbol-p (nth (- n 2) body)))
           `(rule ,name (premises ,@(butlast body 2)) (conclusion ,(car (last body))) ,@sources))
          ((and (= n 2) (= lines 1) (shanks-rules--line-symbol-p (car body)))
           (error "Rules file: rule %s has no premises, so no line: write it as (rule %s CONCLUSION)" name name))
          ((> lines 1) (error "Rules file: rule %s has %d lines; a rule has one, before its conclusion" name lines))
          ((= lines 0) (error "Rules file: rule %s has premises but no line ─── before its conclusion" name))
          (t (error "Rules file: rule %s's line isn't just before its conclusion, its last element" name)))))

(defconst shanks-rules-judgment-flags '(total effects coinductive pure)
  "The flags a rules file may write before `judgment'.")

(defun shanks-rules--doc-text (s)
  "The docstring S as text: a line break and the spaces around it are
one space, and a blank line separates paragraphs."
  (mapconcat (lambda (para) (string-trim (replace-regexp-in-string "[ \t]*\n[ \t]*" " " para)))
             (split-string s "\n[ \t]*\n") "\n\n"))

(defun shanks-rules--normalize (forms)
  "FORMS, read from a rules file of format 3, with each judgment as
\(judgment NAME (modes M...) (form F...) (notation N) (flags G...)
\(doc D) (ascii-name A) (helpers (OP OP)...) RULE...), each table as
\(table NAME (doc D) (columns C...) (row V...)...) and each operation as
\(operation NAME (arity ...) (doc D)): the flags that can be worked out
\(reports, for a judgment whose rules expect) added, and the helpers
the operations its rules call."
  (let ((ops (cl-loop for f in forms when (eq (car-safe f) 'operation) collect (cadr f))))
    (mapcar
     (lambda (f)
       (cond
        ((and (consp f) (memq 'judgment f) (symbolp (car f))
              (cl-every (lambda (x) (memq x shanks-rules-judgment-flags))
                        (cl-subseq f 0 (cl-position 'judgment f))))
         (let* ((i (cl-position 'judgment f))
                (flags (cl-subseq f 0 i))
                (rest (nthcdr (1+ i) f))
                (ascii (and (symbolp (car rest)) (pop rest)))
                (sig (pop rest))
                (_ (unless (and (consp sig) (symbolp (car sig)))
                     (error "Rules file: judgment %S needs a signature (NAME ARG... [→ OUT...])" sig)))
                (name (car sig))
                (arrow (cl-position '→ (cdr sig)))
                (ins (if arrow (cl-subseq (cdr sig) 0 arrow) (cdr sig)))
                (outs (and arrow (nthcdr (1+ arrow) (cdr sig))))
                (ascii (or ascii name))
                (doc (and (stringp (car rest)) (pop rest)))
                (rules (mapcar #'shanks-rules--rule-parts
                               (cl-remove-if-not (lambda (x) (eq (car-safe x) 'rule)) rest)))
                (other (cl-remove-if (lambda (x) (eq (car-safe x) 'rule)) rest))
                (used nil) (expects nil))
           (dolist (o other)
             (unless (memq (car-safe o) '(notation source))
               (error "Rules file: judgment %s: %S is not (notation ...), (source ...) or a rule" name o)))
           (cl-labels ((walk (x)
                         (when (consp x)
                           (unless (eq (car x) 'quote)
                             ;; with's keys are parts of Γ, not calls.
                             (when (and (eq (car x) 'with) (proper-list-p (cadr x)) (cl-every #'consp (cadr x)))
                               (setq x (cons 'with (cons (mapcar #'cdr-safe (cadr x)) (cddr x)))))
                             (when (eq (car x) 'expect) (setq expects t))
                             (when (and (symbolp (car x)) (memq (car x) ops)) (cl-pushnew (car x) used))
                             (let ((r x)) (while (consp r) (walk (car r)) (setq r (cdr r))))))))
             (dolist (r rules) (walk (cddr r))))
           `(judgment ,name
              (modes ,@(mapcar (lambda (_) 'in) ins) ,@(mapcar (lambda (_) 'out) outs))
              (form ,@ins ,@outs)
              ,@other
              (flags ,@flags ,@(and expects '(reports)))
              ,@(and doc `((doc ,(shanks-rules--doc-text doc))))
              (ascii-name ,ascii)
              (helpers ,@(mapcar (lambda (op) (list op op)) (nreverse used)))
              ,@rules)))
        ((and (eq (car-safe f) 'table) (stringp (nth 2 f)))
         `(table ,(nth 1 f) (doc ,(shanks-rules--doc-text (nth 2 f)))
                 (columns ,@(nth 3 f))
                 ,@(mapcar (lambda (r) (cons 'row r)) (nthcdr 4 f))))
        ((and (eq (car-safe f) 'operation) (stringp (nth 2 f)))
         `(operation ,(nth 1 f) ,@(nthcdr 3 f) (doc ,(shanks-rules--doc-text (nth 2 f)))))
        (t f)))
     forms)))

(defconst shanks-rules--capability-sets '(read send share alias any)
  "The capability sets, which a rules file spells :NAME and Shanks #NAME.")

(defun shanks-rules--host-symbols (form)
  "FORM, read from a rules file, with Shanks's names for what the file
can't spell: each capability set :NAME is #NAME."
  (cond ((and (symbolp form) form (string-prefix-p ":" (symbol-name form))
              (memq (intern (substring (symbol-name form) 1)) shanks-rules--capability-sets))
         (intern (concat "#" (substring (symbol-name form) 1))))
        ((consp form) (cons (shanks-rules--host-symbols (car form))
                            (shanks-rules--host-symbols (cdr form))))
        (t form)))

(defun shanks-rules-file-symbols (form)
  "FORM with each of Shanks's symbols #NAME as a rules file spells it,
:NAME (the inverse of `shanks-rules--host-symbols')."
  (cond ((and (symbolp form) form (string-prefix-p "#" (symbol-name form))
              (memq (intern (substring (symbol-name form) 1)) shanks-rules--capability-sets))
         (intern (concat ":" (substring (symbol-name form) 1))))
        ((consp form) (cons (shanks-rules-file-symbols (car form))
                            (shanks-rules-file-symbols (cdr form))))
        (t form)))

(defun shanks-rules--part (judgment key)
  (cdr (assq key (cddr judgment))))

(defun shanks-rules--from-expr (e ctx)
  "E, an expression of a rules file, as Lisp.  CTX is (HELPERS
OPERATIONS JUDGMENTS LITERALS): the judgment's helpers (short name to
operation), the operations (name to Lisp function), the judgments' and
the literals' names."
  (shanks-let (((helpers ops judgments literals) ctx))
    (cond
     ((not (consp e)) e)
     ((eq (car e) 'quote) e)
     ((eq (car e) 'function)
      (let ((x (cadr e)))
        (list 'function
              (cond ((assq x helpers) (cdr (assq (cadr (assq x helpers)) ops)))
                    ((assq x shanks-rules-vocabulary) (cdr (assq x shanks-rules-vocabulary)))
                    (t (error "Rules file: (function %s) names no helper of this judgment, nor a vocabulary function" x))))))
     ((eq (car e) 'fn)
      (cl-list* 'lambda (cadr e) (mapcar (lambda (x) (shanks-rules--from-expr x ctx)) (cddr e))))
     ((eq (car e) 'cond)
      (cons 'cond (mapcar (lambda (c)
                            (unless (and (consp c) (= (length c) 2))
                              (error "Rules file: %S's clause %S isn't (TEST EXPR)" e c))
                            (list (if (eq (car c) 'else) t (shanks-rules--from-expr (car c) ctx))
                                  (shanks-rules--from-expr (cadr c) ctx)))
                          (cdr e))))
     ((or (assq (car e) helpers) (memq (car e) judgments))
      (cons (car e) (shanks-rules--from-args (cdr e) ctx)))
     ((assq (car e) shanks-rules-vocabulary)
      (cons (cdr (assq (car e) shanks-rules-vocabulary)) (shanks-rules--from-args (cdr e) ctx)))
     ((memq (car e) literals)
      ;; A datum: in Lisp, a list of its elements.
      (cons 'list (cons (list 'quote (car e)) (shanks-rules--from-args (cdr e) ctx))))
     (t (error "Rules file: %S is not in the vocabulary" (car e))))))

(defun shanks-rules--from-args (args ctx)
  (cond ((null args) nil)
        ((consp args) (cons (shanks-rules--from-expr (car args) ctx)
                            (shanks-rules--from-args (cdr args) ctx)))
        (t (error "Rules file: improper argument list"))))

(defun shanks-rules--from-positions (modes args ctx want-expr)
  (cl-loop for a in args for m in modes
           collect (if (eq m want-expr) (shanks-rules--from-expr a ctx) a)))

(defun shanks-rules--from-premise (p ctx modes-of)
  (pcase (car-safe p)
    ((or 'if 'when) (list (car p) (shanks-rules--from-expr (cadr p) ctx)))
    ('do (cons 'do (mapcar (lambda (x) (shanks-rules--from-expr x ctx)) (cdr p))))
    ('expect (cl-list* 'expect (shanks-rules--from-premise (nth 1 p) ctx modes-of) (nth 2 p)
                       (mapcar (lambda (x) (shanks-rules--from-expr x ctx)) (nthcdr 3 p))))
    ('≡ (list '≡ (nth 1 p) (shanks-rules--from-expr (nth 2 p) ctx)))
    ('¬ (cons '¬ (mapcar (lambda (x) (shanks-rules--from-premise x ctx modes-of)) (cdr p))))
    ('with
     (cl-list* 'with
               (or (plist-get shanks-rules--naming :with)
                   (error "Rules file: %S needs a :with macro from the host" p))
               (mapcar (lambda (b)
                         (unless (and (consp b) (symbolp (car b)) (= (length b) 2))
                           (error "Rules file: %S's binding %S isn't (KEY EXPR)" p b))
                         (list (car b) (shanks-rules--from-expr (cadr b) ctx)))
                       (nth 1 p))
               (mapcar (lambda (x) (shanks-rules--from-premise x ctx modes-of)) (nthcdr 2 p))))
    ((or '∀ '∃)
     (unless (eq (nth 2 p) '∈) (error "Rules file: %S needs ∈" p))
     (cl-list* (car p) (nth 1 p) '∈ (shanks-rules--from-expr (nth 3 p) ctx)
               (mapcar (lambda (x) (shanks-rules--from-premise x ctx modes-of)) (nthcdr 4 p))))
    (h (let ((modes (funcall modes-of h)))
         (unless modes (error "Rules file: unknown premise %S" p))
         (cons h (shanks-rules--from-positions modes (cdr p) ctx 'in))))))

(defun shanks-rules--words-used (judgments)
  "The words of Shanks's vocabulary that the rules of JUDGMENTS call,
other than where a helper or judgment of the same name shadows one."
  (let ((used nil))
    (dolist (j judgments used)
      (let ((shadow (append (mapcar #'car (cdr (assq 'helpers (cddr j))))
                            (mapcar #'cadr judgments))))
        (cl-labels ((walk (e)
                      (when (consp e)
                        (unless (eq (car e) 'quote)
                          (when (and (symbolp (car e)) (assq (car e) shanks-rules-vocabulary)
                                     (not (memq (car e) shadow)) (proper-list-p e))
                            (cl-pushnew (car e) used))
                          (let ((r e)) (while (consp r) (walk (car r)) (setq r (cdr r))))))))
          (dolist (r (cl-remove-if-not (lambda (x) (eq (car-safe x) 'rule)) (cddr j)))
            (walk (cdr (assq 'premises (cddr r))))
            (walk (cdr (assq 'conclusion (cddr r))))))))))

(defun shanks-rules-lint (forms)
  "Problems with the rules file FORMS that its spec rules out, as
strings: a call of the vocabulary with the wrong number of arguments;
a format with a directive other than %s; a helper no rule uses, or
declared twice; a judgment's output under expect that isn't _; a
literal or vocabulary word where a metavariable is bound, by ≡ or fn."
  (let* ((vocab (cl-loop for v in (cdr (assq 'vocabulary forms)) collect (cons (car v) (nth 1 v))))
         (literals (cdr (assq 'literals forms)))
         (js (cl-remove-if-not (lambda (f) (eq (car-safe f) 'judgment)) forms))
         (modes (mapcar (lambda (j) (cons (cadr j) (cdr (assq 'modes (cddr j))))) js))
         (problems nil))
    (cl-labels
        ((problem (fmt &rest args) (push (apply #'format fmt args) problems))
         (arity-ok (a n) (cond ((eq a 'n) t)
                               ((integerp a) (= a n))
                               ((consp a) (<= (car a) n (cadr a)))))
         (expr (e where helpers)
           (when (consp e)
             (let ((h (car e)))
               (unless (memq h '(quote))
                 (when (and (symbolp h) (assq h vocab) (not (assq h helpers)) (not (assq h modes))
                            (not (memq h literals)) (proper-list-p e)
                            (not (arity-ok (cdr (assq h vocab)) (length (cdr e)))))
                   (problem "%s: %s takes %s arguments, not %d" where h (cdr (assq h vocab)) (length (cdr e))))
                 (if (eq h 'fn)
                     (progn
                       (dolist (x (cadr e))
                         (when (or (memq x literals) (assq x vocab))
                           (problem "%s: fn's parameter %s is a literal or vocabulary word" where x)))
                       (mapc (lambda (x) (expr x where helpers)) (cddr e)))
                   (let ((rest (cdr e)))
                     (while (consp rest) (expr (car rest) where helpers) (setq rest (cdr rest)))))))))
         (fmt (s where)
           (with-temp-buffer
             (insert s) (goto-char (point-min))
             (while (search-forward "%" nil t)
               (if (eq (char-after) ?s) (forward-char)
                 (problem "%s: format %S has a directive other than %%s" where s)))))
         (judgment-call (p where helpers under-expect)
           (let ((ms (cdr (assq (car p) modes))))
             (cl-loop for a in (cdr p) for m in ms
                      do (if (eq m 'in) (expr a where helpers)
                           (when (and under-expect (not (eq a '_)))
                             (problem "%s: output %S of %s under expect isn't _" where a (car p)))))))
         (premise (p where helpers &optional under-expect)
           (when (consp p)
             (pcase (car p)
               ((or 'when 'if 'do) (mapc (lambda (x) (expr x where helpers)) (cdr p)))
               ('≡ (when (and (symbolp (nth 1 p)) (or (memq (nth 1 p) literals) (assq (nth 1 p) vocab)))
                     (problem "%s: ≡'s pattern %s is a literal or vocabulary word, not a metavariable"
                              where (nth 1 p)))
                   (expr (nth 2 p) where helpers))
               ('¬ (mapc (lambda (q) (premise q where helpers)) (cdr p)))
               ('with (dolist (b (nth 1 p)) (expr (car-safe (cdr-safe b)) where helpers))
                      (mapc (lambda (q) (premise q where helpers)) (nthcdr 2 p)))
               ((or '∀ '∃) (expr (nth 3 p) where helpers)
                (mapc (lambda (q) (premise q where helpers)) (nthcdr 4 p)))
               ('expect (premise (nth 1 p) where helpers t)
                        (fmt (nth 2 p) where)
                        (mapc (lambda (x) (expr x where helpers)) (nthcdr 3 p)))
               (_ (if (assq (car p) modes) (judgment-call p where helpers under-expect)
                    (expr p where helpers)))))))
      (dolist (j js)
        (dolist (x (cdr (assq 'form (cddr j))))
          (when (and (symbolp x) (or (memq x literals) (assq x vocab)))
            (problem "%s: form's %s is a literal or vocabulary word" (cadr j) x)))
        (let* ((name (cadr j))
               (helpers (cdr (assq 'helpers (cddr j))))
               (rules (cl-remove-if-not (lambda (x) (eq (car-safe x) 'rule)) (cddr j)))
               (used nil))
          (dolist (r rules)
            (let ((where (format "%s/%s" name (nth 1 r))))
              (dolist (p (cdr (nth 2 r))) (premise p where helpers))
              (let ((c (cadr (nth 3 r))))
                (cl-loop for a in (cdr c) for m in (cdr (assq name modes))
                         when (eq m 'out) do (expr a where helpers)))
              (let ((walk nil))
                (setq walk (lambda (x) (cond ((symbolp x) (push x used))
                                             ((consp x) (funcall walk (car x)) (funcall walk (cdr x))))))
                (funcall walk (cddr r)))))
          (let ((flags (cdr (assq 'flags (cddr j)))))
            ;; A pure judgment's outputs depend on its inputs alone: it
            ;; reads nothing but its inputs and the file's tables, changes
            ;; nothing, and assumes nothing.
            (when (memq 'pure flags)
              (let ((ops (cl-remove 'table-rows (mapcar #'cadr helpers))))
                (when ops (problem "%s: pure, but calls the operation %s" name (car ops))))
              (when (or (memq 'effects flags) (memq 'reports flags))
                (problem "%s: pure, but has effects or reports" name))
              (when (memq 'coinductive flags)
                (problem "%s: pure, but coinductive (its answers may rest on assumptions)" name))
              (let ((walk nil))
                (setq walk (lambda (x)
                             (when (and (consp x) (not (eq (car x) 'quote)))
                               (when (memq (car x) '(do with))
                                 (problem "%s: pure, but has a %s premise" name (car x)))
                               (when (and (symbolp (car x)) (assq (car x) modes) (not (eq (car x) name))
                                          (not (memq 'pure (cdr (assq 'flags (cddr (assq (car x) (mapcar (lambda (k) (cons (cadr k) k)) js))))))))
                                 (problem "%s: pure, but calls %s, which isn't" name (car x)))
                               (funcall walk (car x)) (funcall walk (cdr x)))))
                (dolist (r rules) (funcall walk (cddr r))))))
          (let ((shorts (mapcar #'car helpers)))
            (dolist (s shorts)
              (when (memq s (cdr (memq s shorts)))
                (problem "%s: helper %s declared twice" name s))
              (when (and rules (not (memq s used)))
                (problem "%s: helper %s is used by no rule" name s)))))))
    ;; Every operation is for some judgment's rules.
    (let ((used (cl-loop for j in js append (mapcar #'cadr (cdr (assq 'helpers (cddr j)))))))
      (dolist (f forms)
        (when (and (eq (car-safe f) 'operation) (not (memq (cadr f) used)))
          (push (format "operation %s is used by no judgment" (cadr f)) problems))))
    (nreverse (delete-dups problems))))

(defun shanks-rules-from-file (file &optional naming)
  "The Lisp forms that define the judgments, rules and tables in FILE,
named by NAMING (see `shanks-rules-include')."
  (let* ((shanks-rules--naming naming)
         (forms (shanks-rules-read-file file))
         (literals (cdr (assq 'literals forms)))
         (ops (cl-loop for f in forms when (eq (car-safe f) 'operation)
                       collect (cons (nth 1 f) (shanks-rules--name 'operation (nth 1 f)))))
         (js (cl-remove-if-not (lambda (f) (eq (car-safe f) 'judgment)) forms))
         (names (mapcar #'cadr js))
         (modes-of (lambda (j) (cdr (assq 'modes (cddr (assq j (mapcar (lambda (x) (cons (cadr x) x)) js))))))))
    (unless (equal (cdr (assq 'format forms)) '(3))
      (error "Rules file %s: not format 3" file))
    ;; Each word the file's vocabulary declares must be one this reader
    ;; implements, and a rule may use only those declared.
    (let ((declared (mapcar #'car (cdr (assq 'vocabulary forms)))))
      (dolist (w declared)
        (unless (assq w shanks-rules-vocabulary)
          (error "Rules file %s: the vocabulary has %s, which this doesn't implement" file w)))
      (let ((undeclared (cl-remove-if (lambda (w) (memq w declared)) (shanks-rules--words-used js))))
        (when undeclared
          (error "Rules file %s: rules use %s, which the vocabulary doesn't declare"
                 file (mapconcat #'symbol-name undeclared ", ")))))
    (let ((problems (shanks-rules-lint forms)))
      (when problems
        (error "Rules file %s: %s" file (mapconcat #'identity problems "; "))))
    (let ((seen nil))
      (dolist (j js)
        (dolist (key (delete-dups (list (cadr j) (car (shanks-rules--part j 'ascii-name)))))
          (when (member key seen)
            (error "Rules file %s: two judgments are named %s" file key))
          (push key seen))))
    ;; Every judgment is declared before any rule, as a rule may use
    ;; one declared after its own.
    (let ((parts
           (cl-loop
      for j in js
      for name = (cadr j)
      for ascii = (car (shanks-rules--part j 'ascii-name))
      for rules = (cl-remove-if-not (lambda (x) (eq (car-safe x) 'rule)) (cddr j))
      for call = (shanks-rules--name 'call ascii)
      for helpers = (shanks-rules--part j 'helpers)
      for flags = (shanks-rules--part j 'flags)
      for ctx = (list helpers ops names literals)
      collect
      (cons
       `(shanks-defjudgment ,name ,(shanks-rules--part j 'modes)
          ;; A judgment with no rules is the host's: its function is
          ;; the one the naming says to call.
          :ascii-name ,ascii
          :function ,(if rules (shanks-rules--name 'judgment ascii)
                       (or call (error "Rules file: no function for %s, which has no rules" name)))
          ,@(and call rules `(:call ,call))
          ,@(let ((modes (shanks-rules--part j 'modes)))
              (cond ((not (= (cl-count 'out modes) 1)) nil)
                    ((and rules (not call) (not (memq 'coinductive flags)))
                     `(:value-function ,(intern (format "%s-value" (shanks-rules--name 'judgment ascii)))))
                    ((shanks-rules--name 'value-call ascii)
                     `(:value-function ,(shanks-rules--name 'value-call ascii)))))
          ,@(let ((f (shanks-rules--part j 'form))) (and f `(:form ,f)))
          ,@(let ((n (car (shanks-rules--part j 'notation)))) (and n `(:notation ,n)))
          ,@(and (memq 'total flags) '(:total t))
          ,@(and (memq 'coinductive flags) '(:coinductive t))
          ,@(and (memq ascii (plist-get shanks-rules--naming :cached))
                 (if (memq 'pure flags) '(:cached t)
                   (error "Rules file: %s is cached but not pure" name)))
          ,@(and (memq 'effects flags) '(:traced no))
          ,@(and (memq 'reports flags) `(:report ,(plist-get shanks-rules--naming :report)))
          ,@(and helpers
                 `(:helpers ,(mapcar (lambda (h)
                                       (unless (and (= (length h) 2) (symbolp (car h)) (symbolp (cadr h)))
                                         (error "Rules file: %s's helper %S isn't (SHORT OPERATION)" name h))
                                       (cons (car h)
                                             (or (cdr (assq (cadr h) ops))
                                                 (error "Rules file: %s's helper %s names no operation"
                                                        name (car h)))))
                                     helpers)))
          ,@(let ((d (car (shanks-rules--part j 'doc)))) (and d `(:doc ,d))))
       (and rules
            (list
             `(shanks-defrules ,name
                ,@(mapcar
                   (lambda (r)
                     (let ((premises (cdr (nth 2 r)))
                           (concl (cadr (nth 3 r))))
                       `(,(nth 1 r)
                         ,@(mapcar (lambda (p) (shanks-rules--from-premise p ctx modes-of)) premises)
                         ──────────
                         (,name ,@(shanks-rules--from-positions
                                   (funcall modes-of name) (cdr concl) ctx 'out)))))
                   rules))))))))
      (append (list `(shanks-rules-literals ,@literals)
                    `(dolist (op ',ops) (setf (alist-get (car op) shanks-rules-operations) (cdr op))))
              (cl-loop for f in forms when (eq (car-safe f) 'table)
                       append (shanks-rules--from-table f))
              (mapcar #'car parts)
              (apply #'append (mapcar #'cdr parts))))))

(defmacro shanks-rules-include (file &rest naming)
  "Define the judgments, rules and tables in FILE, a rules file,
relative to the file being compiled or loaded.

A rules file names judgments (by their ascii-name), operations and
tables in plain ASCII, and NAMING says how to make Lisp names of them:
:judgment, :operation and :table are formats, with %s for the name, for
the function a judgment's rules compile to, the function that is an
operation, and the constant that holds a table.  :judgments,
:operations, :tables and :calls are alists of exceptions, from a name to
a Lisp symbol; :calls gives, for a judgment, the function that rules
call to use it, if it is not the function its rules compile to (it may
add caching, say), and for a judgment with no rules, its function.
:report is the function that reports an error from an expect premise.
:with is the macro a with premise compiles to.  :value-calls gives,
for a judgment with one output, the function that gives that output
alone, if the host has its own.  :cached lists the pure judgments, by
ASCII name, whose answers are worth remembering."
  (let ((dir (file-name-directory (or (macroexp-file-name) default-directory))))
    `(progn ,@(shanks-rules-from-file (expand-file-name file dir) naming))))

(provide 'shanks-rules)

;;; shanks-rules.el ends here
