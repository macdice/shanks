;;; shanks-grammar-tests.el --- Tests of the grammar language and Pony's grammar  -*- lexical-binding: t -*-

;; Run with: emacs -Q --batch -L . -l tests/lisp/shanks-grammar-tests.el -f ert-run-tests-batch-and-exit

(setq load-prefer-newer t)
(require 'ert)
(require 'shanks-grammar)
(require 'shanks-parser)

;;; A small grammar over a list of tokens (TYPE . VALUE)

(defvar shanks-grammar-test--toks nil)

(defun shanks-grammar-test--peek () (car (car shanks-grammar-test--toks)))
(defun shanks-grammar-test--next () (pop shanks-grammar-test--toks))
(defun shanks-grammar-test--num-p (type) (eq type 'num))
(defun shanks-grammar-test--end-p (type) (null type))
(defun shanks-grammar-test--error (fmt &rest args)
  (signal 'error (list (apply #'format fmt args))))

(shanks-defgrammar shanks-grammar-test
    (:prefix "shanks-grammar-test--g-"
     :peek shanks-grammar-test--peek :next shanks-grammar-test--next :value cdr
     :error shanks-grammar-test--error
     :classes ((NUM . shanks-grammar-test--num-p) (END . shanks-grammar-test--end-p))
     :class-names ((NUM . "a number") (END . "the end")))

  (atom "a value" :inline
    NUM@n | "(" sum@n ")" => n)

  (product "a product"
    atom@n (* "*" atom@+ms) => (apply #'* n ms))

  (sum "a sum"
    product@n (* "+" product@+ps | "-" negate@+ps) => (apply #'+ n ps))

  (negate "a negated product"
    product@n => (- n))

  (list "numbers"
    "[" [NUM@+ns (* "," NUM@+ns)] "]" => ns)

  (top "an expression"
    (list@v | sum@v) END => v))

(defun shanks-grammar-test--parse (&rest toks)
  (setq shanks-grammar-test--toks
        (mapcar (lambda (x) (if (numberp x) (cons 'num x) (cons (intern x) x))) toks))
  (shanks-grammar-test--g-top))

(ert-deftest shanks-grammar-parses ()
  (should (= (shanks-grammar-test--parse 1 "+" 2 "*" 3) 7))
  (should (= (shanks-grammar-test--parse "(" 1 "+" 2 ")" "*" 3) 9))
  (should (= (shanks-grammar-test--parse 10 "-" 2 "-" 3) 5))
  (should (equal (shanks-grammar-test--parse "[" "]") nil))
  (should (equal (shanks-grammar-test--parse "[" 1 "," 2 "]") '(1 2))))

(ert-deftest shanks-grammar-errors ()
  ;; A rule that cannot start returns `shanks-grammar-nomatch'; once it
  ;; has started, a missing element is a syntax error naming it.
  (should (eq (shanks-grammar-test--parse "*") shanks-grammar-nomatch))
  (should (equal (cadr (should-error (shanks-grammar-test--parse 1 "+")))
                 "expected a product"))
  (should (string-match-p "the end"
                          (cadr (should-error (shanks-grammar-test--parse 1 2))))))

(ert-deftest shanks-grammar-prints-like-ponyc ()
  ;; Rules print last defined first, as ponyc's do.  atom is inlined, as
  ;; ponyc's PRINT_INLINE() rules are; negate is a single rule reference,
  ;; so it is inlined too; and the alternatives repeated in sum go to a
  ;; rule antlr_0, as ponyc's printer does.
  (should (equal (shanks-grammar-antlr 'shanks-grammar-test)
                 (concat "top\n  : (list | sum) END\n  ;\n\n"
                         "list\n  : '[' (NUM (',' NUM)*)? ']'\n  ;\n\n"
                         "sum\n  : product antlr_0*\n  ;\n\n"
                         "product\n  : (NUM | ('(' sum ')')) ('*' (NUM | ('(' sum ')')))*\n  ;\n\n"
                         "antlr_0\n  : '+' product\n  | '-' product\n  ;\n\n"))))

;;; Pony's grammar against ponyc's

(defconst shanks-grammar-test--pony.g
  (expand-file-name "../data/pony.g" (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest shanks-grammar-matches-pony.g ()
  "Shanks's grammar prints exactly the parser rules of ponyc's pony.g."
  (let ((theirs (shanks-grammar-antlr-section
                 (with-temp-buffer (insert-file-contents shanks-grammar-test--pony.g)
                                   (buffer-string))))
        (ours (shanks-grammar-antlr 'shanks-pony)))
    (should theirs)
    (unless (equal ours theirs)
      ;; Name the first rule that differs.
      (let ((o (split-string ours "\n\n")) (th (split-string theirs "\n\n")))
        (while (and o th (equal (car o) (car th))) (pop o) (pop th))
        (ert-fail (list :ours (car o) :ponyc (car th)))))))

(defun shanks-grammar-test--ok (src)
  (condition-case err (progn (shanks-parse-string src "x.pony") t)
    (shanks-syntax-error (cadr err))))

(ert-deftest shanks-grammar-annotations ()
  ;; Annotations go where ponyc's grammar puts them, and nowhere else.
  (should (eq t (shanks-grammar-test--ok
                 "actor \\nodoc\\ Main\n  new \\a(1)\\ create(env: Env) =>\n    if \\likely\\ true then None end\n    match 1 | \\b, c(x, y)\\ 1 => None end")))
  (should (stringp (shanks-grammar-test--ok
                    "actor Main\n  new create(env: Env) =>\n    let \\nodoc\\ x = 1")))
  (should (stringp (shanks-grammar-test--ok "actor \\a()\\ Main"))))

(ert-deftest shanks-grammar-ponyc-syntax-checks ()
  ;; Programs ponyc's parser takes but its syntax pass rejects.
  (dolist (case '(("type Foo" . "a type alias must specify a type")
                  ("class @Foo" . "class cannot specify C api")
                  ("actor @Foo[A]" . "generic actor cannot specify C api")
                  ("class Foo\n  fun m() =>\n    compile_intrinsic\n    \"x\""
                   . "a compile intrinsic must be the entire body")))
    (should (string-match-p (regexp-quote (cdr case))
                            (shanks-grammar-test--ok (car case)))))
  (should (eq t (shanks-grammar-test--ok "actor @Main\n  new create(env: Env) => None")))
  ;; A parenthesised jump is an expression, so code may follow it.
  (should (eq t (shanks-grammar-test--ok
                 "actor Main\n  fun foo(): U64 =>\n    (return 0)\n    2"))))

(ert-deftest shanks-grammar-missing-bar ()
  ;; (a b) for (a | b) reads as a call of a with the argument b; as a
  ;; takes no arguments, compiling the grammar says so.
  (let ((err (should-error
              (macroexpand-all
               '(shanks-defgrammar shanks-grammar-test-bad
                    (:prefix "shanks-grammar-test-bad-" :peek ignore :next ignore
                     :value ignore :error error)
                  (top "a top" (a b) => t)
                  (a "an a" "x")
                  (b "a b" "y"))))))
    (should (string-match-p "missing its `|'" (cadr err))))
  ;; An empty alternative is an error too.
  (should-error (shanks-grammar--merge-suffixes '(a | | b))))
