;;; shanks-match.el --- Pattern matching for tagged lists  -*- lexical-binding: t -*-

;;; Commentary:

;; Shanks's data is mostly lists headed by a tag: (seq E...), (binop OP
;; A B), (or OPTIONAL KID...).  `pcase' can take them apart, but it
;; matches anything, so its patterns must say which symbols are
;; literal: `(binop ,op ,a ,b).  These macros fix one convention, that
;; the head of a list is its tag, so nothing needs quoting:
;;
;;   (shanks-case node
;;     ((seq . kids)        (mapcan #'refs kids))
;;     ((or _ . kids)       (mapcan #'refs kids))
;;     ((repeat kid)        (refs kid))
;;     ((rule name)         (list name))
;;     (_                   nil))
;;
;; Patterns in `shanks-case':
;;
;;   _                    anything
;;   SYMBOL               anything, bound to SYMBOL
;;   nil t :key "s" 42    themselves; 'SYMBOL matches SYMBOL
;;   (TAG P... . REST)    a list headed by the symbol TAG, its other
;;                        elements matching P..., and REST the rest
;;   ((TAG...) P...)      the same, headed by any of the TAGs.  Write a
;;                        list tagged quote as ((quote) P...), as Lisp
;;                        reads (quote x) as 'x
;;   (_ P...)             the same, headed by anything
;;   P@var                P, bound to var too: ((union isect)@k . ts)
;;                        binds the tag to k, (_@r . args) any head to r,
;;                        and (param n (:pred f)@c) an element to c
;;   (:list P... . REST)  a list without a tag: P... match its elements
;;   (:or P...)           any of the P
;;   (:pred F)            anything for which (F value) is true
;;   (:pcase PATTERN)     a `pcase' pattern, for anything else
;;
;; A clause is (PATTERN [:as VAR] [:if EXPR] BODY...): VAR is bound to
;; the whole value, and the clause applies only if EXPR is true.
;;
;; `shanks-let' and `shanks-let*' destructure instead, as
;; `cl-destructuring-bind' does: in their patterns every symbol is a
;; variable, ((c . e) EXPR) taking the car and cdr of EXPR's value.
;;
;; All expand into `pcase', so they cost nothing at run time.

;;; Code:

(require 'pcase)
(require 'cl-lib)

(defun shanks-match--literal-p (p)
  (or (null p) (eq p t) (keywordp p) (stringp p) (numberp p)))

(defun shanks-match--suffix-var (x)
  "VAR if X is a symbol @VAR (VAR starting with a letter)."
  (and (symbolp x) (string-match "\\`@\\([[:alpha:]].*\\)\\'" (symbol-name x))
       (intern (match-string 1 (symbol-name x)))))

(defun shanks-match--split-binding (x)
  "(P . VAR) if X is a symbol P@VAR, such as _@r or tag@k."
  (and (symbolp x)
       (string-match "\\`\\([^@]+\\)@\\([[:alpha:]][^@]*\\)\\'" (symbol-name x))
       (cons (intern (match-string 1 (symbol-name x)))
             (intern (match-string 2 (symbol-name x))))))

(defun shanks-match--merge (ps)
  "The elements PS of a list pattern (maybe dotted), with each element
followed by a symbol @VAR, or written P@VAR, made (:as VAR P)."
  (cond ((atom ps) ps)
        ((and (consp (cdr ps)) (shanks-match--suffix-var (cadr ps)))
         (shanks-match--merge
          (cons (list :as (shanks-match--suffix-var (cadr ps)) (car ps)) (cddr ps))))
        ((shanks-match--split-binding (car ps))
         (let ((b (shanks-match--split-binding (car ps))))
           (cons (list :as (cdr b) (car b)) (shanks-match--merge (cdr ps)))))
        (t (cons (car ps) (shanks-match--merge (cdr ps))))))

(defun shanks-match--pattern (p)
  "The `pcase' pattern for the `shanks-case' pattern P."
  (when (and (consp p) (not (memq (car p) '(quote :pcase :pred :or :as))))
    (setq p (shanks-match--merge p)))
  (cond
   ((shanks-match--literal-p p) (if (memq p '(nil t)) (list 'quote p) p))
   ((symbolp p) p)
   ((vectorp p) (list '\` (vconcat (mapcar #'shanks-match--qelement p))))
   ((eq (car p) 'quote) p)
   ((eq (car p) :pcase) (cadr p))
   ((eq (car p) :pred) (list 'pred (cadr p)))
   ((eq (car p) :or) (cons 'or (mapcar #'shanks-match--pattern (cdr p))))
   ((eq (car p) :as) (list 'and (nth 1 p) (shanks-match--pattern (nth 2 p))))
   ((eq (car p) :list) (list '\` (shanks-match--qtail (cdr p))))
   (t (list '\` (cons (shanks-match--qhead (car p)) (shanks-match--qtail (cdr p)))))))

(defun shanks-match--qhead (head)
  "The backquote pattern for a list's tag."
  (cond
   ((eq (car-safe head) :as)
    (list '\, (list 'and (nth 1 head) (cadr (shanks-match--qhead (nth 2 head))))))
   ((eq head '_) (list '\, '_))
   ((symbolp head) (list '\, (list 'quote head)))
   ((and (consp head) (null (cdr head)) (symbolp (car head)))
    (list '\, (list 'quote (car head))))
   ((and (consp head) (cl-every #'symbolp head))
    (list '\, (cons 'or (mapcar (lambda (s) (list 'quote s)) head))))
   (t (error "Not a tag in a pattern: %S" head))))

(defun shanks-match--qelement (p)
  "The backquote pattern for P as an element of a list."
  (if (and (consp p) (not (memq (car p) '(quote :pcase :pred :or :as))))
      (cadr (shanks-match--pattern p))   ; a nested list: its backquoted shape
    (list '\, (shanks-match--pattern p))))

(defun shanks-match--qtail (ps)
  "The backquote pattern for the elements PS of a list, maybe dotted."
  (cond ((null ps) nil)
        ((atom ps) (list '\, (shanks-match--pattern ps)))
        (t (cons (shanks-match--qelement (car ps)) (shanks-match--qtail (cdr ps))))))

(defun shanks-match--clause (clause)
  (let* ((pattern (shanks-match--pattern (car clause)))
         (rest (cdr clause)) as guard)
    (while (memq (car rest) '(:as :if))
      (if (eq (pop rest) :as) (setq as (pop rest)) (setq guard (pop rest))))
    (when as (setq pattern (list 'and as pattern)))
    (when guard (setq pattern (list 'and pattern (list 'guard guard))))
    (cons pattern rest)))

(defmacro shanks-case (expr &rest clauses)
  "Evaluate EXPR and do the first of CLAUSES whose pattern it matches.
Each clause is (PATTERN [:as VAR] [:if GUARD] BODY...); see the
commentary of shanks-match.el for patterns.  Without a match, nil."
  (declare (indent 1) (debug (form &rest (sexp body))))
  `(pcase ,expr ,@(mapcar #'shanks-match--clause clauses)))

(defun shanks-match--binder (p)
  "The `pcase' pattern for the destructuring pattern P."
  (cond
   ((or (shanks-match--literal-p p) (symbolp p)) p)
   ((vectorp p) (list '\` (vconcat (mapcar #'shanks-match--bqelement p))))
   ((eq (car p) :case) (shanks-match--pattern (cadr p)))
   (t (list '\` (shanks-match--bqtail p)))))

(defun shanks-match--bqelement (p)
  (if (and (consp p) (not (eq (car p) :case)))
      (cadr (shanks-match--binder p))
    (list '\, (shanks-match--binder p))))

(defun shanks-match--bqtail (ps)
  (cond ((null ps) nil)
        ((atom ps) (list '\, (shanks-match--binder ps)))
        (t (cons (shanks-match--bqelement (car ps)) (shanks-match--bqtail (cdr ps))))))

(defmacro shanks-let (bindings &rest body)
  "Bind the variables in the patterns of BINDINGS, then do BODY.
Each binding is (PATTERN EXPR), where every symbol in PATTERN is a
variable (and _ binds nothing): ((a . b) (cons 1 2)) binds a to 1 and
b to 2.  (:case P) in a pattern is a `shanks-case' pattern."
  (declare (indent 1) (debug ((&rest (sexp form)) body)))
  `(pcase-let ,(mapcar (lambda (b) (list (shanks-match--binder (car b)) (cadr b))) bindings)
     ,@body))

(defmacro shanks-let* (bindings &rest body)
  "Like `shanks-let', but each binding sees the ones before it."
  (declare (indent 1) (debug ((&rest (sexp form)) body)))
  `(pcase-let* ,(mapcar (lambda (b) (list (shanks-match--binder (car b)) (cadr b))) bindings)
     ,@body))

(provide 'shanks-match)

;;; shanks-match.el ends here
