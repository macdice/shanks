;;; shanks-grammar-tests.el --- Tests of the parser driven by pony-0.78.2.grammar  -*- lexical-binding: t -*-

;; Run with: emacs -Q --batch -L . -l tests/lisp/shanks-grammar-tests.el -f ert-run-tests-batch-and-exit

(setq load-prefer-newer t)
(require 'ert)
(require 'cl-lib)
(require 'shanks-grammar)
(require 'shanks-parser)

(defconst shanks-grammar-test--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defun shanks-grammar-test--tree (n)
  "N, ponyc's tree, as a list: (TK_... VALUE? CHILD...)."
  (and n (append (list (shanks-pn-id n))
                 (and (shanks-pn-value n) (list (shanks-pn-value n)))
                 (and (shanks-pn-flags n) (list (shanks-pn-flags n)))
                 (mapcar #'shanks-grammar-test--tree (shanks-pn-kids n)))))

(defun shanks-grammar-test--parse (src)
  "(TREE . ERRORS) for SRC, TREE as a list."
  (let ((r (shanks-grammar-parse (shanks-lex-string src))))
    (cons (shanks-grammar-test--tree (car r)) (cdr r))))

(defun shanks-grammar-test--ok (src)
  "t if SRC parses, or the syntax error's message."
  (condition-case err (progn (shanks-parse-string src "x.pony") t)
    (shanks-syntax-error (nth 3 err))))

(ert-deftest shanks-grammar-file-read ()
  ;; The grammar file is read when Shanks is compiled: its start, and
  ;; every production a production names, are there.
  (should (eq shanks-grammar-start 'file))
  (maphash (lambda (name prod)
             (dolist (item (cdr prod))
               (cl-labels ((names (it)
                             (pcase it
                               ((or `(rule ,_ . ,ns) `(seq ,_ . ,ns)) ns)
                               (`(seq-stop-after ,_ ,ns ,_) ns)
                               (`(annotate ,n) (list n))
                               ((or `(opt ,i) `(opt-none ,i) `(opt-default ,_ ,i)) (names i))
                               ((or `(if ,_ . ,is) `(while ,_ . ,is)) (mapcan #'names is))
                               (`(if-else ,_ ,a ,b) (mapcan #'names (append a b))))))
                 (dolist (n (names item))
                   (should (or (gethash n shanks-grammar-productions)
                               (error "%s names %s, which isn't there" name n)))))))
           shanks-grammar-productions))

(ert-deftest shanks-grammar-drives-the-lexer ()
  ;; The lexer's symbols, keywords and start-of-line forms are the
  ;; grammar's.
  (should (equal shanks-operators shanks-grammar-lexed-symbols))
  (dolist (k shanks-grammar-keywords)
    (should (or (string-prefix-p "#" (cadr k)) (member (cadr k) shanks-keywords))))
  (should (equal (cdr (assq '\( shanks-newline-forms)) 'LPAREN_NEW))
  ;; A ( that starts a line is another token: a new expression.
  (should (eq (aref (aref (shanks-lex-string "f\n(x)") 1) 0) 'LPAREN_NEW))
  (should (eq (aref (aref (shanks-lex-string "f(x)") 1) 0) '\()))

(ert-deftest shanks-grammar-ponyc-tree ()
  ;; ponyc's tree, children in its order: a method's are its cap, name,
  ;; type parameters, parameters, result, guard, ?, body and docstring;
  ;; an infix operator's, its operands and its ?.
  (let ((tree (car (shanks-grammar-test--parse "primitive P\n  fun f(): U8 ? => 1 +? 2"))))
    (should (equal (car tree) 'TK_FILE))
    (let ((method (nth 1 (nth 6 (nth 1 tree)))))
      (should (equal (mapcar #'car (cddr method))
                     '(TK_NONE TK_ID TK_NONE TK_NONE TK_NOMINAL TK_NONE TK_QUESTION TK_SEQ TK_NONE)))
      (should (equal (nth 1 (nth 9 method))
                     '(TK_PLUS "+" (TK_INT 1) (TK_INT 2) (TK_QUESTION "?"))))))
  ;; A grouped expression is flagged as in parentheses.
  (should (memq 'AST_FLAG_IN_PARENS
                (flatten-tree (car (shanks-grammar-test--parse "primitive P\n  fun f(): U8 => (1)"))))))

(ert-deftest shanks-grammar-ponyc-errors ()
  ;; Syntax errors are ponyc's, from the grammar's descriptions.
  (dolist (case '(("primitive P\n  fun f() =>\n    match 1\n" . "unterminated match expression")
                  ("primitive P\n  fun f() =>\n    try\n      error;\n    end" . "unterminated try expression")
                  ("primitive P\n  fun f() =>\n    while true do\n      break;\n    end" . "unterminated while loop")
                  ("class C\n  var x" . "expected mandatory type declaration on field after x")
                  ("primitive P\n  fun f(x) => None" . "expected mandatory type declaration on parameter after x")
                  ("blah" . "no code found")))
    (should (equal (shanks-grammar-test--ok (car case)) (cdr case))))
  ;; A file can have several, as ponyc goes on after one.
  (should (= 2 (length (cdr (shanks-grammar-test--parse
                             "class C\n  var x\nclass D\n  var y"))))))

(ert-deftest shanks-grammar-skipping-is-only-faster ()
  ;; Skipping a rule whose first tokens can't begin it gives the tree
  ;; that trying it does.
  (let ((src (with-temp-buffer
               (insert-file-contents (expand-file-name "../collections.pony" shanks-grammar-test--dir))
               (buffer-string))))
    (should (equal (shanks-grammar-test--parse src)
                   (let ((shanks-grammar-skip-by-first nil)) (shanks-grammar-test--parse src))))))

(ert-deftest shanks-grammar-annotations ()
  ;; Annotations go where ponyc's grammar puts them, and nowhere else.
  (should (eq t (shanks-grammar-test--ok
                 "actor \\nodoc\\ Main\n  new \\a\\ create(env: Env) =>\n    if \\likely\\ true then None end\n    match 1 | \\b, c\\ 1 => None end")))
  (should (stringp (shanks-grammar-test--ok
                    "actor Main\n  new create(env: Env) =>\n    let \\nodoc\\ x = 1")))
  (should (stringp (shanks-grammar-test--ok "actor \\a()\\ Main")))
  ;; As ponyc's syntax pass: only inline takes an argument, a positive
  ;; one, and ponyint is ponyc's.
  (should (equal (shanks-grammar-test--ok "class C\n  fun \\a(1)\\ f() => None")
                 "annotation 'a' does not accept an argument"))
  (should (equal (shanks-grammar-test--ok "class C\n  fun \\inline(0)\\ f() => None")
                 "'inline' argument must be a positive integer"))
  (should (equal (shanks-grammar-test--ok "class \\ponyint_x\\ C")
                 "annotations starting with 'ponyint' are reserved for internal use"))
  (should (eq t (shanks-grammar-test--ok "class C\n  fun \\inline(2)\\ f() => None"))))

(ert-deftest shanks-grammar-ponyc-syntax-checks ()
  ;; Programs ponyc's parser takes but its syntax pass rejects.
  (dolist (case '(("type Foo" . "a type alias must specify a type")
                  ("class @Foo" . "class cannot specify C api")
                  ("actor @Foo[A]" . "generic actor cannot specify C api")
                  ("class Foo\n  fun m() =>\n    compile_intrinsic\n    \"x\""
                   . "a compile intrinsic must be the entire body")
                  ("primitive P\n  fun f(a: U8, b: U8): U8 => a + b * a"
                   . "Operator precedence is not supported. Parentheses required.")
                  ("primitive P\n  fun f(): U8 =>\n    1 2"
                   . "Use a semi colon to separate expressions on the same line")
                  ("primitive P\n  fun f(): U8 =>\n    None;\n    1"
                   . "Unexpected semicolon, only use to separate expressions on the same line")
                  ("primitive P\n  fun f() =>\n    x: U8 = 1"
                   . "a variable declaration requires 'let' or 'var'")
                  ;; compile_intrinsic and compile_error where they belong.
                  ("class Foo\n  fun m() =>\n    \"a\"\n    \"b\"\n    compile_intrinsic"
                   . "a compile intrinsic must be the entire body")
                  ("class Foo\n  fun m() =>\n    if true then compile_intrinsic end"
                   . "a compile intrinsic must be a method body")
                  ("class Foo\n  fun m() =>\n    compile_error \"r\""
                   . "a compile error must be in an ifdef")
                  ("class Foo\n  fun m() =>\n    ifdef debug then compile_error 3 end"
                   . "a compile error must have a string literal reason for the error")
                  ("class Foo\n  fun m() =>\n    ifdef debug then\n      None\n      compile_error \"r\"\n    end"
                   . "a compile error must be the entire ifdef clause")
                  ;; Build flags.
                  ("use \"foo\" if wombat" . "\"wombat\" is not a valid platform flag")
                  ("use \"foo\" if \"Linux\"" . "\"Linux\" is not a valid user build flag")
                  ("use \"foo\" if \"ndebug\"" . "\"ndebug\" is not a valid user build flag")
                  ;; FFI declarations.
                  ("use @f[U8, U16]()" . "FFI functions must specify a single return type")
                  ("use @f[U8](x: U8 = 3)" . "FFIs parameters cannot have default values")
                  ("use @f[U8](a: U8, ..., b: U8)" . "... must be the last parameter")
                  ;; Types and definitions.
                  ("primitive P\n  fun f(): iso => None" . "function return type: iso")
                  ("primitive P\n  fun f() =>\n    {(): tag => None}" . "lambda return type: tag")
                  ("actor Main[X]" . "the Main actor cannot have type parameters")
                  ("class A[X: A[X] iso^]"
                   . "can't specify ephemeral (^) in a type parameter constraint")
                  ("class B[X: A[Any #read]]"
                   . "a capability set can only appear in a type constraint")
                  ("primitive P\n  fun f(): Any #read => None"
                   . "a capability set can only appear in a type constraint")
                  ("primitive P\n  fun f() =>\n    object\n      let x: U8\n    end"
                   . "object literal fields must be initialized")
                  ("trait T\nprimitive \\nosupertype\\ P is T"
                   . "a 'nosupertype' type cannot specify a provides list")
                  ("class C\n  fun f() =>\n    embed e: U32 = 1"
                   . "Local variables cannot be embedded")
                  ("class C\n  fun f() =>\n    {()(this) => None}"
                   . "use a named capture to capture 'this'")
                  ("class C\n  fun f(g: @{ref (U32): U32}) => None"
                   . "a bare lambda cannot specify a receiver capability")
                  ("class C\n  fun f(g: @{[A](U32): U32}) => None"
                   . "a bare lambda cannot specify type parameters")
                  ("class C\n  fun f(g: @{(U32): U32} ref) => None"
                   . "a bare lambda can only have a 'val' capability")))
    (should (equal (shanks-grammar-test--ok (car case)) (cdr case))))
  (should (eq t (shanks-grammar-test--ok "actor @Main\n  new create(env: Env) => None")))
  (should (eq t (shanks-grammar-test--ok
                 "class A[X: Any #read]\n  fun f[Y: (U8 | Any #send)]() => iftype X <: Any #share then None end")))
  (should (eq t (shanks-grammar-test--ok
                 "use \"foo\" if windows or (\"user\" and not posix)\nuse @f[U8](a: U8, ...)\nclass Foo\n  fun m() =>\n    \"Doc\"\n    compile_intrinsic\n  fun n() =>\n    ifdef debug then None else compile_error \"r\" end")))
  ;; Nothing may follow a jump, even in parentheses (ponyc's
  ;; ParenthesisedReturn2).
  (should (equal "Unreachable code"
                 (shanks-grammar-test--ok
                  "actor Main\n  fun foo(): U64 =>\n    (return 0)\n    2")))
  (should (equal "Unreachable code"
                 (shanks-grammar-test--ok
                  "actor Main\n  fun foo(): U64 =>\n    return 0\n    2")))
  ;; So are operators in parentheses.
  (should (eq t (shanks-grammar-test--ok "primitive P\n  fun f(a: U8, b: U8): U8 => a + (b * a)"))))

;;; shanks-grammar-tests.el ends here
