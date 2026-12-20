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

;;; shanks-rules-tests.el ends here
