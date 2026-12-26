;;; shanks-edit-tests.el --- Tests of the checker-aware editing support  -*- lexical-binding: t -*-

;; Run with: emacs -Q --batch -L . -l tests/lisp/shanks-edit-tests.el -f ert-run-tests-batch-and-exit

;; The program uses only its own types, so these tests don't need
;; ponyc's standard library.

(setq load-prefer-newer t)
(require 'ert)
(require 'shanks)
(require 'shanks-edit)

(defconst shanks-edit-test--source "class Box
  var item: Item = Item
  fun ref take(): Item => item
  fun peek(): Item box => item

class Item
  fun ref poke(): Item => this
  fun look(): Item box => this

class A
class B

actor Main
  new create(env: Env) =>
    let b = Box
    let i = b.peek()
    let a: A = B
")

(defmacro shanks-edit-test--with-buffer (&rest body)
  "Run BODY in a buffer visiting a copy of the test program."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "shanks-edit" t))
          (file (expand-file-name "main.pony" dir)))
     (unwind-protect
         (progn
           (with-temp-file file (insert shanks-edit-test--source))
           (with-current-buffer (find-file-noselect file)
             (unwind-protect
                 (progn (shanks-pony-mode) ,@body)
               (set-buffer-modified-p nil)
               (kill-buffer))))
       (delete-directory dir t))))

(defun shanks-edit-test--goto (regexp &optional offset)
  (goto-char (point-min))
  (re-search-forward regexp)
  (goto-char (+ (match-beginning 0) (or offset 0))))

(defun shanks-edit-test--eldoc ()
  (let (doc)
    (shanks-edit-eldoc (lambda (s &rest _) (setq doc s)))
    doc))

(ert-deftest shanks-edit-types-at-point ()
  (shanks-edit-test--with-buffer
    ;; The method a call calls, as the checker resolved it.
    (shanks-edit-test--goto "b\\.peek" 3)
    (should (equal (shanks-edit-test--eldoc) "fun Box.peek(): Item box"))
    ;; The inferred type of a local.
    (shanks-edit-test--goto "let i" 4)
    (should (equal (shanks-edit-test--eldoc) "let i : Item box"))))

(ert-deftest shanks-edit-type-hints ()
  (shanks-edit-test--with-buffer
    (shanks-edit-type-hints-mode 1)
    (let ((hints (mapcar (lambda (o)
                           (cons (save-excursion
                                   (goto-char (overlay-start o))
                                   (buffer-substring (line-beginning-position) (point)))
                                 (substring-no-properties (overlay-get o 'after-string))))
                         shanks-edit--hints)))
      (should (equal (cdr (assoc "    let i" hints)) ": Item box"))
      (should (assoc "    let b" hints))
      ;; A declared type gets no hint.
      (should-not (assoc "    let a" hints)))))

(ert-deftest shanks-edit-typed-completion ()
  (shanks-edit-test--with-buffer
    ;; After a local whose type was inferred, mid-edit (x. alone doesn't
    ;; parse): its members, with what a box receiver can't call marked.
    (goto-char (point-max))
    (insert "    i.")
    (let* ((r (shanks-edit-completion-at-point))
           (names (all-completions "" (nth 2 r)))
           (annotate (plist-get (nthcdr 3 r) :annotation-function)))
      ;; create is the constructor every class without one gets.
      (should (equal (sort names #'string<) '("create" "look" "poke")))
      (should (string-match-p "needs ref" (funcall annotate "poke")))
      (should-not (string-match-p "needs" (funcall annotate "look"))))
    ;; After a call: the members of what it returns, with fields.
    (insert "look().")
    (let ((names (all-completions "" (nth 2 (shanks-edit-completion-at-point)))))
      (should (equal (sort names #'string<) '("create" "look" "poke"))))
    ;; After a parenthesised expression.
    (delete-region (line-beginning-position) (point))
    (insert "    (b.peek()).")
    (let ((names (all-completions "" (nth 2 (shanks-edit-completion-at-point)))))
      (should (equal (sort names #'string<) '("create" "look" "poke"))))
    (delete-region (line-beginning-position) (point))
    (insert "    b.")
    (let ((names (all-completions "" (nth 2 (shanks-edit-completion-at-point)))))
      (should (equal (sort names #'string<) '("create" "item" "peek" "take"))))))

(ert-deftest shanks-edit-typed-definition ()
  (shanks-edit-test--with-buffer
    (shanks-edit-test--goto "b\\.peek" 3)
    (let ((x (shanks-edit--typed-definition (point))))
      (should x)
      (should (equal (xref-item-summary x) "fun Box.peek(): Item box"))
      (should (= (xref-file-location-line (xref-item-location x)) 4)))))

(ert-deftest shanks-edit-explain-error ()
  (shanks-edit-test--with-buffer
    (shanks-edit-test--goto "let a")
    (shanks-edit-explain-error)
    (let ((text (with-current-buffer "*Shanks explanation*" (buffer-string))))
      (should (string-match-p "right side must be a subtype of left side" text))
      (should (string-match-p "✗ B [a-z]+\\^? <: A ref" text))
      (should (string-match-p "rule S-Nominal" text)))
    (kill-buffer "*Shanks explanation*")))

(defconst shanks-edit-test--capability-source "class Item
  fun ref poke(): Item => this

class Holder
  var item: Item ref = Item

actor Main
  new create(env: Env) =>
    let b: Item box = Item
    b.poke()
    let h: Holder iso = recover iso Holder end
    let r: Item ref = Item
    h.item = r
    let v = recover iso
      let w: Item val = recover val Item end
      w
    end
    var s: Item ref = Item
    recover s = Item end
    let c = consume val r
")

(ert-deftest shanks-edit-explain-capability-errors ()
  ;; Each kind of capability error is explained by the rule that fails.
  (let ((shanks-edit-test--source shanks-edit-test--capability-source))
    (shanks-edit-test--with-buffer
      (let* ((a (shanks-edit-analysis))
             (explain (lambda (line)
                        (let ((e (cl-find line (shanks-edit-analysis-errors a) :key #'car)))
                          (should e)
                          (shanks-check-explanation-text (gethash e (shanks-edit-analysis-traces a)))))))
        (dolist (case '((10 "✗ box may call a ref method" "✗ box ≤ ref")
                        (13 "✗ iso ◁ Item ref" "✗ iso ⇝ ref (write)")
                        (14 "✗ recover Item val to iso" "rule Rec-Immutable")
                        (19 "✗ Item ref is sendable" "rule Send-Nominal")
                        (20 "✗ ref ⊑ val" "✗ ref ≤ val")))
          (let ((text (funcall explain (car case))))
            (dolist (expected (cdr case))
              (should (string-match-p (regexp-quote expected) text)))
            ;; Catch-all rules whose `when' fails are left out.
            (should-not (string-match-p "-Other" text))))))))

(defconst shanks-edit-test--flow-source "class Item
  fun look(x: U32): Item box => this

actor Main
  new create(env: Env) =>
    let i: Item ref = Item
    let j = consume i
    i.look(1)
    j.look(1, 2)
    j.peek()
")

(ert-deftest shanks-edit-explain-every-error ()
  ;; Every error comes from a rule, and is explained by it: the rule,
  ;; the premise that failed and its values.
  ;; (ponyc stops at its refer pass when a consumed local is used, so
  ;; the expr pass's errors are asked of the program without the consume.)
  (dolist (run `((,shanks-edit-test--flow-source
                  (8 "In rule V-Consumed" "where x = i"))
                 (,(replace-regexp-in-string "let j = consume i" "let j = i"
                                             shanks-edit-test--flow-source t t)
                  (9 "In rule Invoke" "|args| ≤ |params(m)|" "m = Item.look")
                  (10 "In rule MC-NotFound" "this premise fails: find-method(ρ, x)" "x = peek"))))
    (let ((shanks-edit-test--source (car run)))
      (shanks-edit-test--with-buffer
        (let ((a (shanks-edit-analysis)))
          (dolist (case (cdr run))
            (let ((e (cl-find (car case) (shanks-edit-analysis-errors a) :key #'car)))
              (should e)
              (let ((text (shanks-check-explanation-text
                           (gethash e (shanks-edit-analysis-traces a)))))
                (dolist (expected (cdr case))
                  (should (string-match-p (regexp-quote expected) text))))))
          ;; Every error has an explanation.
          (dolist (e (shanks-edit-analysis-errors a))
            (should (gethash e (shanks-edit-analysis-traces a)))))))))

(defconst shanks-edit-test--branch-source
  "actor Main
  new create(env: Env) =>
    var s: String iso = recover String end
    let n: U32 = 3
    let k: U32
    if n > 2 then
      k = 1
    end
    while n > 0 do
      let t = consume s
    end
")

(ert-deftest shanks-edit-explain-branch-errors ()
  ;; Errors where branches meet are explained by the rules too, with
  ;; the flow facts shown as such.
  (let ((shanks-edit-test--source shanks-edit-test--branch-source))
    (shanks-edit-test--with-buffer
      (let ((a (shanks-edit-analysis)))
        (dolist (case '((5 "In rule End-Scope" "where v = k")
                        (10 "In rule Loop-Exit" "{env, s, n, k (undefined)}" "entry = s (consumed)")))
          (let ((e (cl-find (car case) (shanks-edit-analysis-errors a) :key #'car)))
            (should e)
            (let ((text (shanks-check-explanation-text
                         (gethash e (shanks-edit-analysis-traces a)))))
              (dolist (expected (cdr case))
                (should (string-match-p (regexp-quote expected) text))))))))))
