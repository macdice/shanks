;;; ops-trace.el --- record what the checker's operations do  -*- lexical-binding: t; -*-

;; A trace of the host operations, for other hosts of the rules file:
;; while ponyc's unit tests are checked, each call of an operation whose
;; arguments and result are plain data (no structures, hash tables or
;; floats) is recorded, at most PER-OP different ones of each.  Then each
;; recorded call is made again outside any program, with no type, method
;; or flow state: one that gives the same result is marked pure, as a
;; function of its arguments alone.  A port can replay the pure entries
;; to test its operations one at a time, before whole programs.
;;
;;   tools/extract-ponyc-tests.py ~/src/ponyc /tmp/ponyc-tests.el
;;   emacs -Q --batch -L . -l tools/ops-trace.el \
;;     --eval '(shanks-ops-trace "/tmp/ponyc-tests.el" "pony-0.78.2.trace")'
;;
;; The file is in the rules file's s-expression subset (capability sets
;; written :read and so on), one entry a line:
;;
;;   (call OP (ARG...) RESULT PURE)
;;
;; A judgment named as the operation it replaced (with-cap, say) is
;; traced too; its RESULT is the list of its outputs, or t or nil.
;;
;; PURE is t or nil.  Its header says how many calls were seen and kept.

(require 'shanks)
(require 'shanks-check)
(require 'shanks-rules)
(require 'cl-lib)

(defvar shanks-ops-trace-per-op 200 "Different calls kept for each operation.")
(defvar shanks-ops-trace--table nil "OP -> list of (ARGS . RESULT), newest first.")
(defvar shanks-ops-trace--seen nil "OP -> calls seen.")
(defvar shanks-ops-trace--depth 0)

(defun shanks-ops-trace--plain-p (x &optional budget)
  "Whether X is plain data of modest size: symbols, integers, strings and
lists of them.  BUDGET counts atoms left."
  (let ((budget (or budget (list 300))))
    (cl-labels ((ok (x)
                  (cl-decf (car budget))
                  (and (> (car budget) 0)
                       (cond ((integerp x) t)
                             ((symbolp x) (shanks-ops-trace--portable-symbol-p x))
                             ((stringp x) (not (multibyte-string-p x)))
                             ((consp x) (and (ok (car x)) (ok (cdr x))))))))
      (ok x))))

(defun shanks-ops-trace--portable-symbol-p (sym)
  "Whether SYM prints the same in Emacs Lisp and Scheme, as the rules
file's subset allows: not a Pony name with a prime (b'), say."
  (let ((name (symbol-name sym)))
    (or (null sym) (eq sym t)
        (and (string-prefix-p "#" name)
             (memq (intern (substring name 1)) shanks-rules--capability-sets))
        (and (> (length name) 0)
             (not (string-match-p "[]['\\|`,\"#?;() ]" name))
             (not (string-match-p "\\`[-+]?[0-9.]" name))))))

(defun shanks-ops-trace--operations ()
  "Each operation of the rules file with the Lisp function Shanks runs
for it: (OP . FUNCTION)."
  (let* ((forms (shanks-rules-read-file
                 (expand-file-name "spec/pony-0.78.2/pony-0.78.2.rules"
                                   (file-name-directory (locate-library "shanks-check")))))
         (exceptions
          (with-temp-buffer
            (insert-file-contents (locate-library "shanks-check.el"))
            (goto-char (point-min))
            (search-forward "(shanks-rules-include")
            (goto-char (match-beginning 0))
            (plist-get (cddr (read (current-buffer))) :operations))))
    (append
     (cl-loop for f in forms
              when (eq (car-safe f) 'operation)
              collect (let ((op (cadr f)))
                        (cons op (or (cdr (assq op exceptions))
                                     (intern (format "shanks-check--%s" op))))))
     ;; The judgments that replaced operations, named as they were: a
     ;; call gives the list of outputs (or t or nil, for a predicate).
     (cl-loop for f in forms
              when (and (eq (car-safe f) 'judgment)
                        (equal (list (cadr f)) (cdr (assq 'ascii-name (cddr f)))))
              collect (cons (cadr f) (intern (format "shanks-check--%s-rules" (cadr f))))))))

(defun shanks-ops-trace--advice (op &optional value)
  "Advice recording OP's calls; VALUE for a value function, whose result
is recorded as the list of it."
  (lambda (fn &rest args)
    (let* ((given (let ((shanks-ops-trace--depth (1+ shanks-ops-trace--depth)))
                    (apply fn args)))
           (result (if value (list given) given)))
      (cl-incf (gethash op shanks-ops-trace--seen 0))
      (let ((kept (gethash op shanks-ops-trace--table)))
        (when (and (< (length kept) shanks-ops-trace-per-op)
                   (shanks-ops-trace--plain-p args)
                   (shanks-ops-trace--plain-p result)
                   (not (assoc args kept)))
          (puthash op (cons (cons (copy-tree args) (copy-tree result)) kept)
                   shanks-ops-trace--table)))
      given)))

(defun shanks-ops-trace--replay (fn args)
  "FN applied to ARGS outside any program, or the symbol `error'."
  (let ((shanks-check--entities (make-hash-table :test 'eq))
        (shanks-check--package-entities (make-hash-table :test 'equal))
        (shanks-check--tparams nil) (shanks-check--env nil) (shanks-check--state nil)
        (shanks-check--entity nil) (shanks-check--method nil) (shanks-check--errors nil))
    (condition-case nil (apply fn args) (error 'error))))

(defun shanks-ops-trace (tests out)
  "Check ponyc's unit tests from TESTS (as extract-ponyc-tests.py writes
them), recording the operations' calls, and write the trace to OUT."
  (load tests nil t)
  (setq shanks-ops-trace--table (make-hash-table :test 'eq)
        shanks-ops-trace--seen (make-hash-table :test 'eq))
  (let ((ops (cl-remove-if-not (lambda (o) (fboundp (cdr o))) (shanks-ops-trace--operations))))
    ;; A total judgment with a value function is called through that,
    ;; which gives its one output alone: record it as the list of outputs.
    (dolist (o ops)
      (let ((v (intern (format "%s-value" (cdr o)))))
        (advice-add (cdr o) :around (shanks-ops-trace--advice (car o)) '((name . shanks-ops-trace)))
        (when (and (fboundp v) (plist-get (alist-get (car o) shanks-rules-judgments) :total))
          (advice-add v :around (shanks-ops-trace--advice (car o) t) '((name . shanks-ops-trace))))))
    (unwind-protect (shanks-check-oracle)
      (dolist (o ops)
        (advice-remove (cdr o) 'shanks-ops-trace)
        (let ((v (intern (format "%s-value" (cdr o)))))
          (when (fboundp v) (advice-remove v 'shanks-ops-trace)))))
    (let ((pure 0) (total 0))
      (with-temp-file out
        (insert ";; Calls of the checker's host operations, recorded by tools/ops-trace.el\n"
                ";; while ponyc's unit tests were checked: (call OP (ARG...) RESULT PURE).\n"
                ";; PURE: the same result again outside any program.  Plain data only.\n\n")
        (dolist (o ops)
          (let ((kept (reverse (gethash (car o) shanks-ops-trace--table))))
            (insert (format ";; %s: %d calls seen, %d kept\n" (car o)
                            (gethash (car o) shanks-ops-trace--seen 0) (length kept)))
            (dolist (k kept)
              (let ((p (equal (shanks-ops-trace--replay (cdr o) (car k)) (cdr k))))
                (cl-incf total) (when p (cl-incf pure))
                (insert (shanks-ops-trace--print
                         (list 'call (car o) (car k) (cdr k) (if p t nil)))
                        "\n"))))))
      (message "%d calls kept, %d pure" total pure))))

(defun shanks-ops-trace--print (form)
  "FORM printed in the rules file's subset: nil for (), %NAME for the
capability sets."
  (let ((print-escape-newlines t) (print-length nil) (print-level nil))
    (prin1-to-string (shanks-rules-file-symbols form))))

(provide 'ops-trace)

;;; ops-trace.el ends here
