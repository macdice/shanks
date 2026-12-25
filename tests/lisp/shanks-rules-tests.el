;;; shanks-rules-tests.el --- Tests of the inference-rule language  -*- lexical-binding: t -*-

;; Run with: emacs -Q --batch -L . -l tests/lisp/shanks-rules-tests.el -f ert-run-tests-batch-and-exit

(setq load-prefer-newer t)
(require 'ert)
(require 'shanks-rules)

;; A small language: numbers and booleans, with a typing judgment
;; ⊢ e : τ (e in, τ out) and subtyping between them.

(shanks-rules-literals Nat Bool Top num true false if+ plus)

(shanks-defjudgment ≤ (in in)
  :function shanks-rules-test--sub
  :notation "%s ≤ %s"
  :form (σ τ))

(shanks-defrules ≤
  (Refl ───── (≤ τ τ))
  (Top  ───── (≤ τ Top)))

(shanks-defjudgment ⊢ (in out)
  :function shanks-rules-test--type
  :notation "⊢ %s : %s"
  :form (e τ)
  :helpers ((nat . natnump)))

(shanks-defrules ⊢
  (T-Num   (if (nat n))
           ─────────
           (⊢ (num n) Nat))
  (T-True  ───────── (⊢ true Bool))
  (T-False ───────── (⊢ false Bool))
  (T-Plus  (⊢ a σ) (≤ σ Nat)
           (⊢ b τ) (≤ τ Nat)
           ─────────
           (⊢ (plus a b) Nat))
  (T-If    (⊢ c Bool)
           (⊢ a τ) (⊢ b τ)
           ─────────
           (⊢ (if+ c a b) τ))
  (T-If-Top (⊢ c Bool)
            ─────────
            (⊢ (if+ c _ _) Top)))

(shanks-defjudgment all-nat (in)
  :function shanks-rules-test--all-nat)

(shanks-defrules all-nat
  (All (∀ e ∈ es (⊢ e Nat))
       (¬ (≡ nil es))
       ─────────
       (all-nat es)))

(shanks-defjudgment pair (in out out)
  :function shanks-rules-test--pair)

(shanks-defrules pair
  (Swap (≡ (@ whole (a . b)) p)
        ─────────
        (pair p (cons b a) whole)))

(ert-deftest shanks-rules-typing ()
  (should (equal (shanks-rules-test--type '(num 3)) '(Nat)))
  (should (equal (shanks-rules-test--type '(plus (num 1) (num 2))) '(Nat)))
  (should (null (shanks-rules-test--type '(plus (num 1) true))))
  (should (null (shanks-rules-test--type '(num -1))))
  ;; The first rule that applies gives the result; others are tried
  ;; when an earlier one fails.
  (should (equal (shanks-rules-test--type '(if+ true (num 1) (num 2))) '(Nat)))
  (should (equal (shanks-rules-test--type '(if+ true (num 1) false)) '(Top))))

(ert-deftest shanks-rules-patterns ()
  ;; A metavariable used twice must match equal values.
  (should (shanks-rules-test--sub 'Nat 'Nat))
  (should (shanks-rules-test--sub 'Nat 'Top))
  (should (not (shanks-rules-test--sub 'Nat 'Bool)))
  ;; @ names a whole pattern; dotted patterns match conses.
  (should (equal (shanks-rules-test--pair '(1 . 2)) '((2 . 1) (1 . 2))))
  (should (null (shanks-rules-test--pair 7))))

(ert-deftest shanks-rules-quantifiers ()
  (should (shanks-rules-test--all-nat '((num 1) (plus (num 2) (num 3)))))
  (should (not (shanks-rules-test--all-nat '((num 1) true))))
  (should (not (shanks-rules-test--all-nat nil))))

(defvar shanks-rules-test--streams
  '((ones 1 . ones) (ones2 1 . ones3) (ones3 1 . ones2) (alt 1 . alt2) (alt2 2 . alt))
  "Infinite streams by name: each is a head and the name of its tail.")

(shanks-defjudgment ≈ (in in)
  :function shanks-rules-test--same-stream
  :coinductive t
  :helpers ((stream . shanks-rules-test--stream)))

(defun shanks-rules-test--stream (name) (cdr (assq name shanks-rules-test--streams)))

(shanks-defrules ≈
  ;; Two streams are the same if their heads are and their tails are,
  ;; which can only be shown by assuming it while showing it.
  (Stream (≡ (h . a′) (stream a))
          (≡ (h . b′) (stream b))
          (≈ a′ b′)
          ─────────
          (≈ a b)))

(ert-deftest shanks-rules-coinduction ()
  (should (shanks-rules-test--same-stream 'ones 'ones2))
  (should (not (shanks-rules-test--same-stream 'ones 'alt))))

(ert-deftest shanks-rules-format ()
  (let ((text (shanks-rules-format '⊢)))
    (should (string-match-p "⊢ e : τ" text))
    (should (string-match-p "⊢ a : σ    σ ≤ Nat    ⊢ b : τ    τ ≤ Nat" text))
    (should (string-match-p "─+  T-Plus\n⊢ (plus a b) : Nat" text)))
  (should (string-match-p "inferrule" (shanks-rules-latex '≤)))
  (should (string-match-p "class=\"rule\"" (shanks-rules-html '(≤ ⊢)))))

(ert-deftest shanks-rules-string-words ()
  "The string words of the vocabulary behave as the rules file says."
  (should (equal (shanks-rules--string-split "_1" "_") '("" "1")))
  (should (equal (shanks-rules--string-split "a.b.c" ".") '("a" "b" "c")))
  (should (equal (shanks-rules--string-join '("x" "f") ".") "x.f"))
  (should (equal (shanks-rules--string->number "12") 12))
  (should-not (shanks-rules--string->number "1e3"))
  (should-not (shanks-rules--string->number "")))

;; The generated code's shortcuts: a judgment with one output gets a
;; value function, a cached one remembers its outputs, list functions
;; given a fn become loops, and with gives the host's context parts
;; values for its premises.

(shanks-defjudgment double (in out)
  :function shanks-rules-test--double
  :value-function shanks-rules-test--double-value
  :total t :cached t)

(defvar shanks-rules-test--doublings 0)

(shanks-defrules double
  (Double (do (setq shanks-rules-test--doublings (1+ shanks-rules-test--doublings)))
          ─────────
          (double n (* 2 n))))

(shanks-defjudgment doubles (in out)
  :function shanks-rules-test--doubles
  :value-function shanks-rules-test--doubles-value
  :total t)

(shanks-defrules doubles
  (Doubles ─────────
           (doubles ns (mapcar (lambda (n) (car (double n))) ns))))

(defvar shanks-rules-test--depth 0)

(defmacro shanks-rules-test--with (bindings &rest body)
  `(let ,(mapcar (lambda (b) (list (intern (format "shanks-rules-test--%s" (car b))) (cadr b))) bindings)
     ,@body))

(shanks-defjudgment deeper (in out)
  :function shanks-rules-test--deeper
  :total t)

(shanks-defrules deeper
  (Deeper (with shanks-rules-test--with ((depth (+ shanks-rules-test--depth n)))
            (≡ d shanks-rules-test--depth))
          ─────────
          (deeper n d)))

(ert-deftest shanks-rules-shortcuts ()
  "Value functions, caching, loops and with."
  (should (equal (shanks-rules-test--doubles '(1 2 3)) '((2 4 6))))
  (should (equal (shanks-rules-test--doubles-value '(1 2 3)) '(2 4 6)))
  (should (equal (shanks-rules-test--double 5) '(10)))
  ;; Remembered: asking again doesn't apply the rule again.
  (let ((before shanks-rules-test--doublings))
    (shanks-rules-test--double-value 1)
    (should (= shanks-rules-test--doublings before)))
  ;; No closure for the fn: the list function became a loop.
  (should-not (memq 'mapcar (flatten-tree (symbol-function 'shanks-rules-test--doubles-value))))
  ;; with: the part is given its value inside, and put back after.
  (should (equal (shanks-rules-test--deeper 3) '(3)))
  (should (= shanks-rules-test--depth 0))
  (should (string-match-p "with Γ.depth" (shanks-rules-format 'deeper))))

(ert-deftest shanks-rules-align-table ()
  "Tables line up, and docstrings fill under their first character."
  (with-temp-buffer
    (lisp-data-mode)
    (insert "(table t1\n  \"A table whose\n     doc wraps.\"\n  (a b c)\n  (long x y)\n  (s (r w) z))\n")
    (goto-char (point-min)) (forward-line 3)
    (shanks-rules-align-table)
    (should (equal (buffer-string)
                   "(table t1\n  \"A table whose doc wraps.\"\n  (a    b     c)\n  (long x     y)\n  (s    (r w) z))\n"))
    (erase-buffer)
    (insert "  \"One two three four five six seven eight nine ten.  Eleven twelve thirteen fourteen.\"")
    (goto-char 5)
    (shanks-rules-align-table)
    (should (equal (buffer-string)
                   "  \"One two three four five six seven eight nine ten.  Eleven twelve\n   thirteen fourteen.\""))
    (should (equal (shanks-rules--doc-text "One\n   two.\n\n   Three") "One two.\n\nThree"))))

(ert-deftest shanks-rules-rule-lines ()
  "A rule is [PREMISE... ───] CONCLUSION, and the reader says what's wrong."
  (should (equal (shanks-rules--rule-parts '(rule R (j x)))
                 '(rule R (premises) (conclusion (j x)))))
  (should (equal (shanks-rules--rule-parts '(rule R (k x) ─── (j x)))
                 '(rule R (premises (k x)) (conclusion (j x)))))
  (should (equal (shanks-rules--rule-parts
                  '(rule R (source reverse-engineered "ponyc:a.c:3") (source paper "P") (k x) ─── (j x)))
                 '(rule R (premises (k x)) (conclusion (j x))
                        (sources (source reverse-engineered "ponyc:a.c:3") (source paper "P")))))
  (should (equal (shanks-rules--rule-parts
                  (shanks-rules--name-first '(rule (source paper "P") ─── R (j x))))
                 '(rule R (premises) (conclusion (j x)) (sources (source paper "P")))))
  (should (equal (shanks-rules--name-first '(rule (source paper "P") (k x) ─── R (j x)))
                 '(rule R (source paper "P") (k x) ─── (j x))))
  (dolist (bad '(((rule R ─── (j x)) . "no premises, so no line")
                 ((rule R (k x) (j x)) . "no line")
                 ((rule R (k x) ─── (k y) ─── (j x)) . "2 lines")
                 ((rule R ─── (k x) (j x)) . "isn't just before")))
    (should (string-match-p (cdr bad)
                            (condition-case e (progn (shanks-rules--rule-parts (car bad)) "")
                              (error (cadr e)))))))

(ert-deftest shanks-rules-pure-lint ()
  "A pure judgment calls no operation but table-rows, and only pure judgments."
  (let ((problems
         (shanks-rules-lint
          '((vocabulary)
            (operation op (arity 1 1))
            (judgment p1 (modes in) (flags pure) (helpers (op op))
                      (rule R (premises (if (op x))) (conclusion (p1 x))))
            (judgment p2 (modes in) (flags pure coinductive) (helpers)
                      (rule R (premises (q x)) (conclusion (p2 x))))
            (judgment q (modes in) (flags) (helpers)
                      (rule R (premises) (conclusion (q x))))))))
    (dolist (want '("p1: pure, but calls the operation op"
                    "p2: pure, but coinductive (its answers may rest on assumptions)"
                    "p2: pure, but calls q, which isn't"))
      (should (member want problems)))))

(ert-deftest shanks-rules-vocabulary-templates ()
  "Format 4's vocabulary templates: which calls fit them, and the
arities format 3 gets from them."
  (dolist (c '(((map X ∈ L E) (map x ∈ xs (f x)) t)
               ((map X ∈ L E) (map x in xs (f x)) nil)
               ((map X ∈ L E) (map (a . b) ∈ xs a) t)
               ((and E ...) (and) t)
               ((and E ...) (and a b c) t)
               ((cond (C E) ...) (cond (a b) (else c)) t)
               ((cond (C E) ...) (cond (a b c)) nil)
               ((fn (X ...) E) (fn () 1) t)
               ((fn (X ...) E) (fn a 1) nil)
               ((fail FORMAT ARG ...) (fail "x" 1 2) t)
               ((dom Δ) (dom Δ) t)
               ((dom Δ) (dom x) nil)
               ((if C A) (if a b c) nil)))
    (should (eq (and (shanks-rules--template-match-p (nth 0 c) (nth 1 c)) t) (nth 2 c))))
  (should (equal (mapcar (lambda (v) (list (nth 0 v) (nth 1 v)))
                         (shanks-rules--down-vocabulary
                          '(((not X) "") ((if C A) "") ((if C A B) "") ((list X ...) "")
                            ((map X ∈ L E) "") ((map F L) "") ((= A B) "") ((∈ X L) ""))))
                 '((not 1) (if (2 3)) (list n) (map 2) (= 2))))
  (should-error (shanks-rules--down-vocabulary '((not 1 "")))))

;;; shanks-rules-tests.el ends here
