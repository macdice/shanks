;;; shanks-check-tests.el --- Tests of the type and capability checker  -*- lexical-binding: t -*-

;; Run with: emacs -Q --batch -L . -l tests/lisp/shanks-check-tests.el -f ert-run-tests-batch-and-exit
;; The checker is measured against ponyc's own tests by
;; tools/extract-ponyc-tests.py and `shanks-check-oracle'; these are a
;; few quick cases with a small stand-in builtin package.

(setq load-prefer-newer t)
(require 'ert)
(require 'shanks)
(require 'shanks-check)

(defconst shanks-check-tests-builtin "
interface tag Any
primitive None
primitive Bool
  fun op_not(): Bool => compile_intrinsic
primitive U32
  new create(a: U32 = 0) => compile_intrinsic
  fun add(y: U32): U32 => compile_intrinsic
  fun lt(y: U32): Bool => compile_intrinsic
class String
  new create() => None
  fun size(): U32 => 0
  fun ref push(c: U32) => None
")

(defun shanks-check-tests-errors (source)
  "The messages the checker reports for SOURCE."
  (mapcar (lambda (e) (nth 2 e))
          (shanks-check-source source shanks-check-tests-builtin)))

(ert-deftest shanks-check-accepts ()
  (should (null (shanks-check-tests-errors "
class Box
  var n: U32 = 0
  fun ref bump(by: U32): U32 => n = n + by
  fun get(): U32 => n

actor Main
  new create() =>
    let b = Box
    b.bump(3)
    let s: String iso = recover String end
    let t: String val = consume s
    if b.get() < 3 then b.bump(1) end"))))

;; Three things the standard library needed: a type argument left out
;; takes its default, an interface is had by its methods whatever its
;; type arguments, and String val | String iso^ is String val.
(ert-deftest shanks-check-accepts-defaults-and-unions ()
  (should (null (shanks-check-tests-errors "
class D
class C[A: D ref = D]
  new none() => None
interface Get[A]
  fun get(): A
class G is Get[String val]
  fun get(): String val => \"\"
class E
  var c: C = C.none()
  fun f(): C => C.none()
  fun g(x: Get[String box]) => None
  fun h(s: String val) => None
  fun k(b: Bool) =>
    g(G)
    let s = if b then \"a\" else recover String end end
    h(s)"))))

;; A package must load: Pony source files, and C ones only where C FFI
;; is allowed (ponyc's package loading).
(ert-deftest shanks-check-package-loading ()
  (let* ((dir (make-temp-file "shanks-pkg" t))
         (shanks-check-magic-paths (list (cons "cpkg" dir)))
         (src "use \"cpkg\"\nactor Main\n  new create(env: Env) => None"))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "only.c" dir) (insert "int f(void);\n"))
          (should (member "can't load module 'cpkg'" (shanks-check-tests-errors src)))
          (with-temp-file (expand-file-name "p.pony" dir) (insert "primitive P\n"))
          (should-not (member "can't load module 'cpkg'" (shanks-check-tests-errors src)))
          (let ((shanks-check-safe-packages '("builtin")))
            (should (member "this module isn't allowed to do C FFI, so its C source files can't be compiled as shims"
                            (shanks-check-tests-errors src)))))
      (delete-directory dir t))))

;; FFI calls as ponyc's code generation makes them: a call's own return
;; type is the function's, if it is the package's first call; later
;; calls must agree, in C.
;; The machine words the test builtin leaves out, as primitives:
;; enough for their C types.
(defconst shanks-check-tests-words
  "\nprimitive U8\nprimitive U64\nprimitive I64\nprimitive USize\n")

(ert-deftest shanks-check-ffi-codegen ()
  (should (null (shanks-check-tests-errors (concat "
use @foo[U32]()
use @bar[None](x: USize)
actor Main
  new create() =>
    @foo[U64]()
    @foo[I64]()
    @bar(0)
    ifdef windows then @foo[U8]() end" shanks-check-tests-words))))
  (should (equal '("conflicting calls for FFI function: return values have incompatible types")
                 (shanks-check-tests-errors (concat "
use @foo[U32]()
actor Main
  new create() =>
    @foo()
    @foo[U64]()" shanks-check-tests-words))))
  ;; Bool is an i1, U8 an i8: the same size, but ponyc can't convert
  ;; one to the other (cast_ffi_arg's assertion, with no message).
  (should (equal '("conflicting calls for FFI function: return values have incompatible types")
                 (shanks-check-tests-errors (concat "
use @foo[U8]()
actor Main
  new create() =>
    @foo()
    @foo[Bool]()" shanks-check-tests-words))))
  (should (equal '("conflicting calls for FFI function: return values have incompatible types")
                 (shanks-check-tests-errors (concat "
use @foo[None]()
actor Main
  new create() =>
    @foo()
    @foo[U8]()" shanks-check-tests-words))))
  ;; A union parameter is a pointer, and the argument's own type counts.
  (should (equal '("conflicting calls for FFI function: parameters have incompatible types")
                 (shanks-check-tests-errors (concat "
use @foo[None](x: (U32 | None))
actor Main
  new create() =>
    @foo(U32(1))" shanks-check-tests-words))))
  (let ((shanks-check-codegen nil))
    (should (null (shanks-check-tests-errors (concat "
use @foo[U32]()
actor Main
  new create() =>
    @foo()
    @foo[U64]()" shanks-check-tests-words))))))

;; ponyc's syntax pass reports every error, a node's before those
;; within it: the parser's, and those the checker finds.
(ert-deftest shanks-check-syntax-error-order ()
  (should (equal '("actor function must specify body" "... may only appear in FFI declarations")
                 (shanks-check-tests-errors "
actor Main
  new create() =>
    let o = object fun m(...) end")))
  (should (equal '("Value formal parameters not yet supported" "Compile time expressions not yet supported")
                 (shanks-check-tests-errors "
class C[A]
actor Main
  new create() =>
    let c = C[#(1)]"))))

;; A bare lambda can't be a union's member (ponyc's is_x_sub_x).
(ert-deftest shanks-check-bare-lambda-in-union ()
  (should (equal '("right side must be a subtype of left side")
                 (shanks-check-tests-errors "
actor Main
  new create() =>
    let a: (None | @{()}) = @{() => None}"))))

;; ponyc keeps an alias of what is read through this inside the arrow,
;; this->(A!), where a consume doesn't take it away; an alias of what
;; is written seen through box is itself.
(ert-deftest shanks-check-alias-through-this ()
  (should (equal '("function body isn't the result type")
                 (shanks-check-tests-errors "
class Container[A: Any #any]
  var inner: A
  new create(i: A) => inner = consume i
  fun get(): this->A => let tmp = inner; consume tmp
actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
class Container[A: Any #any]
  var inner: A
  new create(i: A) => inner = consume i
  fun get(t: box->A): box->A => let u = t; consume u
  fun get2(): box->A => let u: box->A = inner; let w = u; consume w
actor Main
  new create() => None"))))

;; A C shim with no preprocessor lines can't use a name it doesn't
;; declare, as clang reports it.
(ert-deftest shanks-check-c-undeclared ()
  (let ((file (make-temp-file "shanks-shim" nil ".c")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "struct s { int a; };\nint f(struct s *p, int n) {\n  int k = n;\n  return p->a + k + undeclared_thing;\n}\n"))
          (should (equal '(4 "undeclared_thing") (shanks-check--c-undeclared file)))
          (with-temp-file file
            (insert "#include <stdio.h>\nint f(void) { return printf(\"x\"); }\n"))
          (should (null (shanks-check--c-undeclared file))))
      (delete-file file))))

;; Matches ponyc, but seems suspicious: in a loop, consuming this isn't
;; reported, nor does it stay consumed.
(ert-deftest shanks-check-consume-this-in-loop ()
  (should (null (shanks-check-tests-errors "
class iso C
  fun iso a(): C iso^ =>
    let z = consume this
    while true do let d = consume this end
    z
  fun iso b(): C tag =>
    while true do let z = consume this end
    this"))))

(ert-deftest shanks-check-iso-alias ()
  (should (member "right side must be a subtype of left side"
                  (shanks-check-tests-errors "
actor Main
  new create() =>
    let a: String iso = String
    let b: String iso = a"))))

(ert-deftest shanks-check-consumed ()
  (should (member "can't use a consumed local or field in an expression"
                  (shanks-check-tests-errors "
actor Main
  new create() =>
    let a: String iso = String
    let b: String val = consume a
    a.size()"))))

(ert-deftest shanks-check-unknown-names ()
  (let ((errors (shanks-check-tests-errors "
actor Main
  new create() =>
    let a = String
    a.length()
    b")))
    (should (member "couldn't find 'length' in 'String'" errors))
    (should (member "can't find declaration of 'b'" errors))))

(ert-deftest shanks-check-partial ()
  (let ((errors (shanks-check-tests-errors "
class C
  fun risky(): U32 ? => error
  fun safe(): U32 => risky()
  fun claims(): U32 ? => 3

actor Main
  new create() => None")))
    (should (cl-some (lambda (m) (string-match-p "partial" m)) errors))
    (should (member "function signature is marked as partial but the function body cannot raise an error"
                    errors))))

(ert-deftest shanks-check-box-receiver ()
  (should (member "receiver type is not a subtype of target type"
                  (shanks-check-tests-errors "
class C
  let s: String = String
  fun change() => s.push(1)

actor Main
  new create() => None"))))

(ert-deftest shanks-check-buffer-program ()
  "The entry point Flymake uses: errors in this module only, with lines."
  (let* ((shanks-check-builtin-directory nil)
         (module (let ((shanks--package "$main"))
                   (shanks-parse-string "actor Main\n  new create() =>\n    nope\n" "x.pony")))
         (errors (shanks-check-buffer-program module nil)))
    (should (equal (car errors) '(3 "can't find declaration of 'nope'")))))

(ert-deftest shanks-check-generic-capabilities ()
  "Type parameters with capability sets: what holds for every capability
the parameter could have."
  (should (member "right side must be a subtype of left side"
                  (shanks-check-tests-errors "
class C
  fun f[A](x: A) =>
    let y: A = x

actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
interface tag Shareable
class C[X, Y: X]
  fun f[A: Shareable #share](x: A) =>
    let y: A = x
  fun g(y: Y) =>
    let x: X = consume y
  fun h[A](x: A): A^ => consume x

actor Main
  new create() => None"))))

;;; shanks-check-tests.el ends here

(ert-deftest shanks-check-sound-captures ()
  ;; A capture that may be iso takes the operand's own reference, so the
  ;; operand must be ephemeral: this->String iso, through a ref
  ;; receiver, is a String iso still held by the field.
  (should (equal (shanks-check-tests-errors "
class Holder
  let b: String iso = recover String end
  fun box bad() =>
    match b
    | let b': this->String iso => None
    end")
                 '("this capture is unsound")))
  (should (null (shanks-check-tests-errors "
primitive P
  fun f() =>
    let x: (String iso | None) = recover String end
    match consume x
    | let s: String iso => None
    end"))))

(ert-deftest shanks-check-try-else-flow ()
  ;; The else clause starts where the body may raise an error.
  (should (equal (shanks-check-tests-errors "
primitive P
  fun take(s: String iso) ? => error
primitive P
  fun f() =>
    let s: String iso = recover String end
    try P.take(consume s)? else s.size() end")
                 '("can't use a consumed local or field in an expression"))))

(ert-deftest shanks-check-short-circuit ()
  ;; The right side of `and' may not run.
  (should (member "can't use an undefined variable in an expression"
                  (shanks-check-tests-errors "
primitive P
  fun f() =>
    var x: U32
    let c: Bool = Bool
    c and (x = 1; c)
    x"))))

(ert-deftest shanks-check-jumping-scope ()
  ;; A scope that never finishes leaves only by jumps: a var declared
  ;; without a value must have one on each of them.
  (should (equal (shanks-check-tests-errors "
primitive P
  fun f(a: Bool, b: Bool): U32 =>
    if a then
      var x: U32
      if b then x = 1 else return 0 end
      return x
    end
    0")
                 '("Local variable x is not assigned a value in all code paths")))
  (should (null (shanks-check-tests-errors "
primitive P
  fun f(b: Bool): U32 =>
    var x: U32
    if b then x = 1; return x else x = 2; return x end"))))

(ert-deftest shanks-check-tuple-out-of-any ()
  ;; A tuple can't be read through a tag, nor taken as two isos out of
  ;; one iso.
  (let ((builtin (concat shanks-check-tests-builtin "\nclass C\n")))
    (should (equal (mapcar (lambda (e) (nth 2 e))
                           (shanks-check-source "
primitive P
  fun f(x: Any tag) =>
    match x
    | (let c: C tag, let d: C tag) => None
    end
  fun g(x: Any iso) =>
    match consume x
    | (let a: C iso, let b: C iso) => None
    end
  fun h(x: Any iso) =>
    match consume x
    | (let a: C iso, let b: C tag) => None
    end" builtin))
                   '("this capture violates capabilities" "this capture violates capabilities")))))

(ert-deftest shanks-check-this-viewpoints ()
  ;; this->T in a signature stands for every receiver: a box method
  ;; giving this->X box can't stand in for one giving this->X ref.
  (let ((builtin (concat shanks-check-tests-builtin "\nclass X\n")))
    (should (member "function body isn't the result type"
                    (mapcar (lambda (e) (nth 2 e))
                            (shanks-check-source "
interface I
  fun box get(): this->X ref
class C
  let x: X val = X
  fun box get(): this->X box => x
primitive P
  fun apply(): I => C" builtin))))
    ;; Two references out of an ephemeral iso may be to one object.
    (should (member "function body isn't the result type"
                    (mapcar (lambda (e) (nth 2 e))
                            (shanks-check-source "
class Pair
  var f: (String ref, String ref)
  new iso create() =>
    let s: String ref = String
    f = (s, s)
  fun iso extract(): (String iso^, String iso^) =>
    (consume this).f" builtin))))))

(ert-deftest shanks-check-field-consume ()
  ;; A field may be consumed only to be reassigned in the same
  ;; assignment, which may not use it, nor raise an error, meanwhile.
  (let ((builtin (concat shanks-check-tests-builtin "
class iso C
  new iso create() => None
primitive P
  fun take(c: C iso, n: U32): C iso^ => consume c
  fun fail(c: C iso): C iso^ ? => error
")))
    (cl-flet ((errs (src) (mapcar (lambda (e) (nth 2 e)) (shanks-check-source src builtin))))
      (should (equal (errs "
class H
  var c: C iso = C
  var n: U32 = 0
  fun ref ok() => c = P.take(consume c, n)
  fun ref kept() => let d = consume c")
                     '("consuming a field is only allowed if it is reassigned in the same expression")))
      (should (equal (errs "
class H
  var c: C iso = C
  fun peek(): U32 => (c; 1)
  fun ref used() => c = P.take(consume c, peek())")
                     '("Cannot reference consumed field or a field of the same type after consume or in any function called.")))
      ;; Reading it in the same assignment is reading a consumed field.
      (should (equal (errs "
class H
  var c: C iso = C
  fun ref used() => c = P.take(consume c, (c; 1))")
                     '("can't use a consumed local or field in an expression")))
      (should (equal (errs "
class H
  var c: C iso = C
  fun ref partial() ? => c = P.fail(consume c)?")
                     '("can't reassign to a consumed field in an expression if there is a partial call involved"))))))

(ert-deftest shanks-check-evaluation-order ()
  ;; A call's arguments come before its receiver; a guard that may be
  ;; false, and a then clause, see what came before them on every path.
  (let ((builtin (concat shanks-check-tests-builtin "
class iso C
  new iso create() => None
  fun ref blah(d: C iso): C iso^ => consume d
primitive Sink
  fun apply(c: C iso) => None
")))
    (cl-flet ((errs (src) (mapcar (lambda (e) (nth 2 e)) (shanks-check-source src builtin))))
      (should (equal (errs "
primitive P
  fun f() =>
    var c: C iso = C
    c = c.blah(consume c)")
                     '("can't use a consumed local or field in an expression")))
      (should (equal (errs "
primitive P
  fun f(x: C iso): C iso^ =>
    match U32(1)
    | let q: U32 if (Sink(consume x); false) => C
    else
      consume x
    end")
                     '("can't use a consumed local or field in an expression")))
      (should (equal (errs "
primitive P
  fun f(x: C iso, b: Bool) =>
    try
      if b then Sink(consume x); return end
    then
      Sink(consume x)
    end")
                     '("can't use a consumed local or field in an expression"))))))

(ert-deftest shanks-check-rules-file ()
  ;; The checker is compiled from pony-0.78.2.rules; the functions
  ;; Shanks names for the operations it lists must exist, with the
  ;; arities it gives, and its vocabulary must be the one
  ;; `shanks-rules-include' knows.
  (let* ((file (expand-file-name "spec/pony-0.78.2/pony-0.78.2.rules"
                                 (file-name-directory (locate-library "shanks-check"))))
         (forms (shanks-rules-read-file file)))
    (should (equal (sort (mapcar #'symbol-name (mapcar #'car (cdr (assq 'vocabulary forms)))) #'string<)
                   (sort (mapcar #'symbol-name (mapcar #'car shanks-rules-vocabulary)) #'string<)))
    (dolist (f forms)
      (when (eq (car-safe f) 'operation)
        (let* ((fn (cdr (assq (nth 1 f) shanks-rules-operations)))
               (arity (cdr (assq 'arity (cddr f))))
               (real (and (fboundp fn) (func-arity fn))))
          (should (fboundp fn))
          (should (equal arity (list (car real) (if (eq (cdr real) 'many) 'n (cdr real))))))))
    ;; Names for hosts to build theirs from: plain ASCII, and unique.
    (dolist (kind '(judgment operation table))
      (let ((names (cl-loop for f in forms when (eq (car-safe f) kind)
                            collect (if (eq kind 'judgment)
                                        (cadr (assq 'ascii-name (cddr f)))
                                      (nth 1 f)))))
        (dolist (n names)
          (should (and n (string-match-p "\\`[a-z0-9-]+\\'" (symbol-name n)))))
        (should (= (length names) (length (delete-dups (copy-sequence names)))))))
    ;; Every judgment in the file is the checker's.
    (dolist (f forms)
      (when (eq (car-safe f) 'judgment)
        (should (assq (cadr f) shanks-rules-judgments))))))

(ert-deftest shanks-check-deny-matrix ()
  ;; The rules agree with the deny matrix: a fresh (ephemeral) reference
  ;; may be used as another capability exactly when it may do at least as
  ;; much and denies at least as much, locally and globally; a capability
  ;; is sendable when it denies globally what it denies locally.
  (cl-flet ((covers (a b) (cl-every (lambda (x) (memq x a)) b)))
    (dolist (a shanks-check-deny)
      (should (eq (and (shanks-check-sendable-cap (car a)) t)
                  (equal (nth 2 a) (nth 3 a))))
      (dolist (b shanks-check-deny)
        (should (eq (and (shanks-check-subcap (car a) '^ (car b) nil) t)
                    (and (covers (nth 1 a) (nth 1 b))
                         (covers (nth 2 a) (nth 2 b))
                         (covers (nth 3 a) (nth 3 b)))))))))

(ert-deftest shanks-check-goals-file ()
  ;; pony-0.78.2.goals, Shanks's answers for other readers of the
  ;; rules file to check themselves against, is current.
  (defvar shanks-rules-table-no-write)
  (let ((shanks-rules-table-no-write t)
        (dir (file-name-directory (locate-library "shanks-check"))))
    (load (expand-file-name "tools/rules-table.el" dir) nil t)
    (should (equal (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8))
                       (insert-file-contents (expand-file-name "spec/pony-0.78.2/pony-0.78.2.goals" dir)))
                     (buffer-string))
                   (shanks-rules-table-text)))))

(defun shanks-check-test--portable-problems (file)
  "Where FILE strays from the s-expressions that Emacs Lisp and R7RS
Scheme read alike (see the header of pony-0.78.2.rules): a list of
\(LINE . WHAT)."
  (let ((problems nil))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8)) (insert-file-contents file))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((c (char-after)))
          (cond
           ((eq c ?\()
            ;; () is written nil, which a Scheme reader turns into ().
            (when (looking-at "(\\s-*)")
              (push (cons (line-number-at-pos) "() rather than nil") problems))
            (forward-char))
           ((memq c '(?\s ?\t ?\n ?\r ?\))) (forward-char))
           ;; 'D is (quote D), in both.
           ((eq c ?') (forward-char))
           ((eq c ?\;) (forward-line))
           ((eq c ?\")
            (forward-char)
            (while (not (eq (char-after) ?\"))
              (when (eq (char-after) ?\\)
                (forward-char)
                (unless (memq (char-after) '(?\\ ?\" ?n ?t))
                  (push (cons (line-number-at-pos) (format "string escape \\%c" (char-after))) problems)))
              (forward-char))
            (forward-char))
           (t
            (let* ((start (point))
                   (word (progn (skip-chars-forward "^ \t\n\r();\"") (buffer-substring start (point)))))
              (cond
               ((string-match-p "\\`-?[0-9]+\\'" word))
               ((string-match-p "'" word)
                ;; k' is (k 'NEXT) in Emacs Lisp, the symbol k' in some
                ;; Schemes, and nothing in R7RS: write k′.
                (push (cons (line-number-at-pos start) (format "quote in symbol %s" word)) problems))
               ((string-match-p "\\`[#?']" word)
                (push (cons (line-number-at-pos start) (format "token %s" word)) problems))
               ((string-match-p "[]\\\\|[`,]" word)
                (push (cons (line-number-at-pos start) (format "symbol %s" word)) problems))
               ((string-match-p "\\`[-+.]?[0-9]" word)
                (push (cons (line-number-at-pos start) (format "number-like symbol %s" word)) problems))))))))
)
    (nreverse problems)))

(ert-deftest shanks-check-rules-files-portable ()
  ;; The rules and goals files keep to s-expressions that Emacs Lisp and
  ;; R7RS Scheme read alike, so that a reader in Scheme can use them.
  (let ((dir (file-name-directory (locate-library "shanks-check"))))
    (dolist (f '("spec/pony-0.78.2/pony-0.78.2.rules" "spec/pony-0.78.2/pony-0.78.2.goals"))
      (should (equal (list f (shanks-check-test--portable-problems (expand-file-name f dir)))
                     (list f nil))))))

(ert-deftest shanks-check-rules-lint ()
  ;; The loader refuses what the rules file's spec rules out.
  (let ((problems
         (shanks-rules-lint
          '((vocabulary (not 1 "") (if (2 3) "") (<= 2 ""))
            (literals tag)
            (operation used (arity 1 1))
            (operation orphan (arity 0 0))
            (judgment j (modes in out) (helpers (u used) (u used) (spare used))
                      (rule R (premises (if (<= 1 2 3)) (expect (j x y) "bad %d" x)
                                        (≡ tag x) (if (not (fn (not) x))))
                            (conclusion (j x (u (not x))))))))))
    (dolist (want '("j/R: <= takes 2 arguments, not 3"
                    "j/R: format \"bad %d\" has a directive other than %s"
                    "j/R: output y of j under expect isn't _"
                    "j/R: ≡'s pattern tag is a literal or vocabulary word, not a metavariable"
                    "j/R: fn's parameter not is a literal or vocabulary word"
                    "j: helper u declared twice"
                    "j: helper spare is used by no rule"
                    "operation orphan is used by no judgment"))
      (should (member want problems)))))

(ert-deftest shanks-check-goals-symmetric ()
  ;; ⊓ is symmetric, in the goals as in the rules.
  (let ((dir (file-name-directory (locate-library "shanks-check")))
        (answers (make-hash-table :test 'equal)))
    (dolist (g (shanks-rules-read-file (expand-file-name "spec/pony-0.78.2/pony-0.78.2.goals" dir)))
      (when (eq (car g) '⊓) (puthash (nth 1 g) (nth 2 g) answers)))
    (should (> (hash-table-count answers) 0))
    (maphash (lambda (args answer)
               (should (equal (list args answer)
                              (list args (gethash (list (nth 2 args) (nth 3 args) (nth 0 args) (nth 1 args))
                                                  answers)))))
             answers)))

(ert-deftest shanks-check-newer-rules ()
  ;; One small case for each rule added since the oracle's figures of
  ;; December 2026: the checker reports ponyc's message.
  (dolist (case '(("can't do method chaining on a literal number" . "
primitive P
  fun apply() => U32(1) + 1.>add(1)")
                  ("can't use the name 'tHis', which differs from 'this' only by case" . "
class C
  fun f() =>
    let tHis: U8 = 0")
                  ("interfaces can't have private methods, only traits can" . "
trait T
  new _make()
interface I is T")
                  ("can only use 'this' for a viewpoint in a box function" . "
class C
  fun ref f(x: this->C ref) => None")
                  ("can't reference 'this' in a bare method" . "
class C
  fun @foo() => this")
                  ("cannot add a behaviour (foo) to a class" . "
trait T
  be foo() => None
class C is T")
                  ("a bare lambda cannot specify captures" . "
actor Main
  new create() =>
    let x: @{()} = @{()(env) => None}")
                  ("function body isn't the result type" . "
class val Foo
class val Bar
type FB is (Foo | Bar)
primitive Helper
  fun t[J: FB val](): J ? =>
    iftype J <: Foo val then recover Bar end else error end")
                  ("right side must be a subtype of left side" . "
class C
  fun f() =>
    let b: (String box) = String
    let c: String ref = b")
                  ("not enough type arguments" . "
class C
  fun foo[A](x: U32) => None
  fun f() =>
    let a = this~foo(1)")
                  ("could not infer the type arguments of 'foo' from this call's arguments" . "
primitive Bar
  fun foo[A: Any val = B, B: Any val](b: B) => None
  fun f() => Bar.foo(U32(1))")
                  ("can't use a consumed 'this' in an expression" . "
class iso C
  fun iso f(b: Bool): C iso^ =>
    if b then consume this end
    consume this")
                  ("a match operand cannot have a bare type" . "
class C
  fun f(a: (U32 | @{()})) =>
    match a
    | let _: U32 => None
    end")
                  ("a 'noalloc' method cannot call a bare lambda" . "
class C
  fun \\noalloc\\ go(f: @{(U32): U32}): U32 => f(42)")
                  ("can't use a consumed 'this' in an expression" . "
class iso C
  var f: U32 = 0
  fun iso g(): C iso^ =>
    let z = consume this
    f
    z")
                  ("class function must specify body" . "
class C
  fun f(): None")
                  ("can't assign to an element of a tuple" . "
primitive P
  fun f(t: (U32, U32)) =>
    var foo = t
    foo._2 = U32(3)")
                  ("type parameter shadows existing type" . "
class A[U32]")
                  ("can't reuse name 'B'" . "
trait B
class A[B]")
                  ("can't lookup a _final function" . "
class C
  fun apply() => _final()
  fun _final() => None")
                  ("Consume expressions must specify an identifier or field" . "
actor Main
  new create(env: Env) =>
    let a = \"s\"
    consume a.chop(1)._1")
                  ("can't find declaration of 'y'" . "
actor A
  fun foo(x: None = (let y = None; y)) => y")
                  ("type alias 'A' can't be infinitely recursive" . "
type A is (A | None)")
                  ("Cannot call a literal" . "
primitive Foo
  fun apply() => 1(2)")
                  ("can't reference a method without calling it" . "
class C
  fun f() => let x = g
  fun g() => None")
                  ("an embedded field must be assigned using a constructor" . "
class Foo
  embed _a: Array[U32] = [1]")
                  ("an empty array literal must specify the element type or it must be inferable from context" . "
primitive Foo
  fun apply() => let a = []")
                  ("can't find definition of 'A'" . "
class H[X]
primitive P
  fun f(): Any =>
    object
      fun g() =>
        let x: H[A] = H[A]
    end")
                  ("couldn't find 'dispose' in 'None'" . "
actor Main
  new create(env: Env) =>
    with x = None do None end")
                  ("actor function must specify body" . "
actor Main
  new create(env: Env) =>
    let o = object
      fun x() \"s\"
    end")
                  ("in a type, 'this' can only be used as a viewpoint" . "
use @x[this](x: this)")
                  ("a capability set can only appear in a type constraint" . "
class C
  fun f(a: {()} #read) => None")
                  ("type parameter name \"x\" must start A-Z" . "
class C
  fun f(a: {[x]()}) => None")
                  ("type parameter name \"x\" must start A-Z" . "
class C[x]
  fun f() => this")
                  ("actor behaviour cannot specify bareness" . "
actor A
  be @b() => None")
                  ("can't reference 'this' in a default argument" . "
class C
  let _x: U8 = 1
  fun f(a: U8 = _x) => None")
                  ("illegal type for parameter" . "
trait B
class A
class C[T: Any #read]
  fun bad(x: (B val & T->A ref)) => None")
                  ("illegal type for parameter" . "
trait B
class A
class C
  fun box bad(x: (this->A ref & this->B val)) => None")
                  ("the subtype in an iftype condition must be a type parameter or a tuple of type parameters" . "
trait T
primitive P
  fun foo[A: T]() =>
    iftype P <: A then None end")
                  ("use return only to exit early from a method, not at the end" . "
primitive P
  fun f(): U8 =>
    return 1")
                  ("Can't call an FFI function in a default method or behavior" . "
trait T
  fun f() => @printf(\"\".cstring())")
                  ("_ isn't allowed for a variable in a with block" . "
class D
  new create() => None
  fun dispose() => None
primitive P
  fun f() =>
    with _ = D do None end")
                  ("the compiler can't yet match a whole tuple" . "
class A
class B
primitive N
primitive P
  fun f(x: ((A | N), B)) =>
    match x
    | let p: ((A, B) | (N, B)) => None
    end")
                  ("not safe to write right side to left side" . "
class S
class Boxed
  var f: S box = S
primitive P
  fun bad(i: Boxed trn, t: S trn) =>
    i.f = t")
                  ("can't apply a capability to a tuple type alias" . "
class A
type Pair is (A, A)
primitive P
  fun f(x: Pair val) => None")
                  ("can't specify a capability for an alias to a type parameter in a constraint" . "
type Id[X] is X
class A
primitive P
  fun f[T: A iso, U: Id[T] iso]() => None")
                  ("can't lookup an _init function that a primitive can provide" . "
trait HasInit
  fun val _init() => None
primitive P is HasInit
  fun _init() => None
primitive Q
  fun f(h: HasInit val) => h._init()")
                  ("You can't consume an expression that isn't local" . "
struct S
  var ptr: U8 = 0
primitive P
  fun f(): U8 => consume S.ptr")
                  ("can't reference a parameter in a default argument" . "
primitive P
  fun f(a: U8 = ({() => a })()) => None")
                  ("invalid provides type. Can only be interfaces, traits and intersects of those." . "
class X1
class C is X1")
                  ("provided method 'foo' differs only in case from 'fOo'" . "
trait T
  fun foo(): U32 => 1
class C is T
  let fOo: U32 = 2")
                  ("constraint contains a tuple; tuple types can't be used as type constraints" . "
type Pair is (U32, U32)
class C[T: Pair]")
                  ("_final cannot create actors or send messages" . "
actor A
  be b() => None
class C
  let a: A = A
  fun _final() => a.b()")
                  ("a _final method must use box as the receiver capability" . "
class C
  fun ref _final() => None")
                  ("a 'noalloc' method cannot call a behaviour, because calling one sends a message" . "
actor A
  be b() => None
  fun \\noalloc\\ f() => b()")
                  ("can't consume let or embed fields" . "
class D
  let s: String = String
class C
  var d: D = D
  fun ref f() => d.s = consume d.s")
                  ("identity comparison between disjoint concrete types" . "
class A
class B
primitive P
  fun f(a: A, b: B): Bool => a is b")
                  ("function signature is marked as partial but the function body cannot raise an error" . "
primitive P
  fun apply() ? => apply()?")
                  ("specialization is unreachable because a previous guard matches all the same types" . "
class C[A]
  fun f(): U32 => 0
  fun f(): U32 iftype A <: Any => 1
  fun f(): U32 iftype A <: U32 => 2")
                  ("can't read from '_'" . "
primitive P
  fun f() => _ = _ = None")))
    (should (equal (list (car case) (cl-some (lambda (m) (string-prefix-p (car case) m))
                                             (shanks-check-tests-errors (cdr case))))
                   (list (car case) t)))))

(ert-deftest shanks-check-cascades ()
  ;; As ponyc, an error is reported once: an expression a part of which
  ;; has failed, an array literal after its first bad element, a call
  ;; naming an argument its method doesn't have, a call on a type that
  ;; has an error, and anything after an error of an earlier pass.
  (dolist (case '((("array element not a subtype of specified array type") . "
class Array[A]
  new create() => None
  fun ref push(a: A) => None
trait iso T
class iso C1 is T
class iso C2 is T
primitive Foo
  fun apply(): Array[(C1 | C2)] =>
    let c1: C1 = C1
    let c2: C2 = C2
    [c1; c2]")
                  (("not a parameter name") . "
primitive M
  fun m(a: U32, b: U32) => None
primitive P
  fun apply() =>
    M.m(U32(1), \"x\" where d = U32(1))")
                  (("type argument is outside its constraint") . "
class C
trait X
class E[T: X]
  fun f(arg: C) => None
primitive P
  fun apply() => E[C].f(U32(1))")
                  (("can't use an undefined variable in an expression") . "
primitive P
  fun apply(): U32 =>
    var x: U32
    repeat
      if true then break end
      x = 1
    until true end
    x")))
    (should (equal (cons (car case) (shanks-check-tests-errors (cdr case)))
                   (cons (car case) (car case))))))

(ert-deftest shanks-check-captures ()
  ;; What a lambda or an object literal captures must be a local or a
  ;; field where it is written.
  (dolist (case '((("cannot capture \"z\", variable not defined") . "
class C
  fun f() =>
    let o = object
      fun g(): U32 => z
    end")
                  (("cannot capture \"m\", can only capture fields, parameters and local variables") . "
class C
  fun f() =>
    let l = {()(m) => None }
  fun m() => None")
                  (("declaration of 'x' appears after use") . "
class C
  fun f() =>
    {()(x) => None }
    let x = U32(0)")
                  ;; A literal that captures nothing and has no fields is a
                  ;; primitive, which has eq.
                  (() . "
class C
  fun f(n: U32) =>
    let o = object
      fun h(): Bool => eq(this)
    end
    let p = object
      fun g(): U32 => n
    end")))
    (should (equal (cons (car case) (shanks-check-tests-errors (cdr case)))
                   (cons (car case) (car case))))))

(ert-deftest shanks-check-constraints-of-defaults-and-inferred ()
  ;; A type argument left to its default, or inferred from a call's
  ;; arguments, must be within its constraint; an inferred one widens
  ;; to a constraint with a single capability.
  (dolist (case '((("type argument is outside its constraint") . "
class C[X, Y: X = X!]
primitive P
  fun f[Z](c: C[Z]) => None")
                  (("type argument is outside its constraint") . "
class A
primitive P
  fun f[T: A val](t: T) => None
  fun g(a: A ref) => f(a)")
                  (() . "
class A
primitive P
  fun f[T: A box](t: T) => None
  fun g(a: A trn) => f(consume a)")))
    (should (equal (cons (car case) (shanks-check-tests-errors (cdr case)))
                   (cons (car case) (car case))))))

(ert-deftest shanks-check-parameter-arrows ()
  ;; T^->X with T an ephemeral trn reads two references through val; a
  ;; P->X is checked for each capability P may have; a fun whose result
  ;; is written None may have any body.
  (dolist (case '((("right side must be a subtype of left side") . "
class P
  var f: (String, String) = (String, String)
  new trn create() => None
primitive H
  fun take[T: P trn](p: P trn): T^->(String ref, String ref) => (consume p).f
  fun g() =>
    (let a: String val, let b: String ref) = H.take[P trn](P)")
                  (("function body isn't the result type") . "
class P
primitive H
  fun f[T: P ref](s: T->String ref): String val => s")
                  (() . "
primitive H
  fun f(): None => U32(1)")))
    (should (equal (cons (car case) (shanks-check-tests-errors (cdr case)))
                   (cons (car case) (car case))))))

(ert-deftest shanks-check-arrow-model ()
  ;; Arrows as ponyc models them: one whose left side has a capability
  ;; set is split into each capability, the parameter narrowed on both
  ;; sides at once; through an ephemeral iso or trn, two references that
  ;; may not be sendable are seen through val, but a sendable part of a
  ;; tuple keeps its own capability.
  (dolist (case '((("function body isn't the result type") . "
class H
  var pair: (String, String) = (String, String)
primitive P
  fun f[T: H #any](pair: T^->(String ref, String ref)): String iso^ ? =>
    iftype T <: H iso then pair._1 else error end")
                  (("function body isn't the result type") . "
class A
primitive P
  fun f[T: A #read](x: T->String ref): String val => x")
                  (() . "
class A
primitive P
  fun f[T: A #read](x: T): T->A box => x")
                  (() . "
class O
class B
primitive P
  fun f[T: O iso, U: B iso](x: (String iso, String val, String val)):
    T^->(U->(String iso, String ref, String ref)) => consume x")))
    (should (equal (cons (car case) (shanks-check-tests-errors (cdr case)))
                   (cons (car case) (car case))))))

(ert-deftest shanks-check-entity-form ()
  ;; Rules about a definition's own shape, checked before its methods.
  (should (equal (shanks-check-tests-errors "
primitive Main
  fun f() => None")
                 '("Main must be an actor")))
  (should (member "Can't have fields in primitive"
                  (shanks-check-tests-errors "
primitive P
  let x: U32 = 0
actor Main
  new create() => None")))
  (should (member "traits and interfaces can't be recursive"
                  (shanks-check-tests-errors "
trait A is B
trait B is A
actor Main
  new create() => None")))
  (should (member "multiple possible bodies for method f, local disambiguation required"
                  (shanks-check-tests-errors "
trait A
  fun f(): U32 => 1
trait B
  fun f(): U32 => 2
class C is (A & B)
actor Main
  new create() => None")))
  ;; A body found through another provided trait is the one it gets.
  (should (null (shanks-check-tests-errors "
trait A
  fun f(): U32
trait B is A
  fun f(): U32 => 2
class C is (A & B)
actor Main
  new create() => None"))))

(ert-deftest shanks-check-literal-ranges ()
  ;; As ponyc checks them: an unsigned type takes a negated literal as
  ;; the value it wraps to.
  (should (equal (shanks-check-tests-errors "
actor Main
  new create() =>
    let a: U32 = 4294967296")
                 '("Literal value is out of range for type (U32)")))
  (should (null (shanks-check-tests-errors "
actor Main
  new create() =>
    let a: U32 = 4294967295
    let b: U32 = -4294967295")))
  (should (null (shanks-check-tests-errors "
actor Main
  new create() =>
    let b: U32 = -1
    None"))))

(ert-deftest shanks-check-member-shadowing ()
  ;; A local can't take the name of a field or method of its definition.
  (should (member "can't reuse name 'x'"
                  (shanks-check-tests-errors "
actor Main
  let x: U32 = 0
  new create() =>
    let x: U32 = 1"))))

(ert-deftest shanks-check-unreachable-else ()
  ;; An else clause after cases that cover every operand is reported,
  ;; but not where every case jumps away, as ponyc doesn't look then.
  (should (equal (shanks-check-tests-errors "
primitive P
  fun f(x: (String | None)): U32 =>
    match x
    | let s: String => 1
    | None => 0
    else
      2
    end
actor Main
  new create() => None")
                 '("match is exhaustive, the else clause is unreachable")))
  (should (null (shanks-check-tests-errors "
primitive P
  fun f(x: (String | None)) ? =>
    match x
    | let s: String => return
    | None => error
    else
      error
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-field-init-return ()
  ;; A field initialiser runs in no method: of a named type, or of an
  ;; object literal that is an actor, which runs in its constructor.
  (should (member "return must occur in a method body"
                  (shanks-check-tests-errors "
primitive P
  fun f(c: Bool): U32 =>
    let a = object
      let x: U32 = if c then return 1 else 2 end
      be show() => None
    end
    0
actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
primitive P
  fun f(c: Bool): U32 =>
    let a = object
      let x: U32 = if c then return 1 else 2 end
    end
    0
actor Main
  new create() => None"))))

(ert-deftest shanks-check-struct-in-used-union ()
  ;; A used value can't have a union type with a struct among its members.
  (should (member "this expression's value would have the type (S iso^ | U32 val^), and a struct can't be a member of a union type"
                  (shanks-check-tests-errors "
struct S
actor Main
  new create() =>
    let c: Bool = Bool
    let r = if c then S else U32 end
    None"))))

(ert-deftest shanks-check-missing-type-args ()
  ;; A type used as a value infers no type arguments, and a method whose
  ;; parameters don't mention its type parameters can't infer them.
  (should (member "not enough type arguments"
                  (shanks-check-tests-errors "
class W[A]
  fun get(): U32 => 0
actor Main
  new create() =>
    W.get()")))
  (should (member "not enough type arguments"
                  (shanks-check-tests-errors "
primitive Q
  fun foo[A](x: U32) => None
actor Main
  new create() =>
    Q.foo(U32)"))))

(ert-deftest shanks-check-destructure-intersection ()
  (should (member "can't destructure an intersection using assignment, use pattern matching instead"
                  (shanks-check-tests-errors "
primitive P
  fun f(x: (U32, ((U32, U32) & (U32, U32)))) =>
    (let a, (let b, let c)) = x
actor Main
  new create() => None"))))

(ert-deftest shanks-check-semicolons ()
  ;; Statements on one line need a `;' between them, and a `;' can't end
  ;; a line.
  (dolist (case '(("let a: U32 = 1 let b: U32 = 2" .
                   "Use a semi colon to separate expressions on the same line")
                  ("let a: U32 = 1;\n    let b: U32 = 2" .
                   "Unexpected semicolon, only use to separate expressions on the same line")))
    (let ((err (should-error (shanks-parse-string
                              (concat "actor Main\n  new create() =>\n    " (car case))
                              "main.pony")
                             :type 'shanks-syntax-error)))
      (should (string-match-p (regexp-quote (cdr case)) (nth 3 err)))))
  (should (shanks-parse-string "actor Main\n  new create() =>\n    let a: U32 = 1; let b: U32 = 2"
                               "main.pony")))

(ert-deftest shanks-check-use-commands ()
  (should (equal (shanks-check-tests-errors "
use \"notest:foo\"
use x = \"lib:foo\"
use \"cdefine:2BAD=1\"
use \"cdefine:=1\"
use \"cincludedir:\"
use \"cdefine:GOOD=1\"
actor Main
  new create() => None")
                 '("Use scheme notest: not found"
                   "Use scheme lib: may not have an alias"
                   "cdefine: macro name (the text before '=') must be a C identifier"
                   "cdefine: requires a macro name"
                   "cincludedir: requires a path"))))

(ert-deftest shanks-check-dontcare-forms ()
  (should (member "can't use '_' as a type name"
                  (shanks-check-tests-errors "
class C
  let x: (_ | None) = None
actor Main
  new create() => None")))
  (should (member "can't have a case with `_` only, use an else clause"
                  (shanks-check-tests-errors "
primitive P
  fun f(x: (U32 | None)): U32 =>
    match x
    | let y: U32 => y
    | _ => 0
    end
actor Main
  new create() => None")))
  ;; A case with a guard and no pattern is fine.
  (should (null (shanks-check-tests-errors "
primitive P
  fun f(x: U32): U32 =>
    match x
    | if x < 3 => 1
    else 0
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-self-dependent-default ()
  (should (equal (shanks-check-tests-errors "
class C[X = C]
actor Main
  new create() => None")
                 '("default type argument for 'X' depends on itself"))))

(ert-deftest shanks-check-unreachable-cases ()
  (should (member "match contains unreachable cases"
                  (shanks-check-tests-errors "
primitive P
  fun f(x: (String | None)): U32 =>
    match x
    | let s: String => 1
    | None => 0
    | let n: None => 2
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-inherited-specialisations ()
  ;; A guard of its own comes before those it inherits, unless it is the
  ;; same as one, which it replaces.
  (should (member "specialization is unreachable because a previous guard matches all the same types"
                  (shanks-check-tests-errors "
trait T
  fun f[X: Any val](x: X): U32 => 0
  fun f[X: Any val](x: X): U32 iftype X <: U32 val => 2
class C is T
  fun f[X: Any val](x: X): U32 iftype X <: (U32 val | String val) => 22
actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
trait T
  fun f[X: Any val](x: X): U32 => 0
  fun f[X: Any val](x: X): U32 iftype X <: U32 val => 2
class C is T
  fun f[X: Any val](x: X): U32 iftype X <: U32 val => 22
actor Main
  new create() => None"))))

(ert-deftest shanks-check-needless-casts ()
  (should (member "Cannot cast to subtype"
                  (shanks-check-tests-errors "
trait Baz
class Bar is Baz
primitive P
  fun f(a: Bar): Baz ? => a as Baz
actor Main
  new create() => None")))
  (should (member "Cannot cast to same type"
                  (shanks-check-tests-errors "
class Bar
primitive P
  fun f(a: Bar): Bar ? => a as Bar
actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
class Bar
primitive P
  fun f(a: (Bar | None)): Bar ? => a as Bar
actor Main
  new create() => None"))))

(ert-deftest shanks-check-conflicting-inference ()
  ;; Types inferred for one parameter conflict unless one is a subtype
  ;; of the other.
  (should (member "the arguments give conflicting types for type parameter 'A'"
                  (shanks-check-tests-errors "
primitive Q
  fun foo[A: Any val](a: A, b: A) => None
actor Main
  new create() =>
    Q.foo(U32, \"x\")")))
  (should (null (shanks-check-tests-errors "
trait Tr
class C is Tr
primitive Q
  fun foo[A: Any val](a: A, b: A) => None
actor Main
  new create() =>
    let t: Tr val = recover val C end
    let c: C val = recover val C end
    Q.foo(t, c)"))))

(ert-deftest shanks-check-sendable-captures ()
  ;; An iso or val lambda, or an actor object literal, is made by a
  ;; constructor whose parameters, what it captures, must be sendable.
  (should (member "this parameter must be sendable (iso, val or tag)"
                  (shanks-check-tests-errors "
primitive P
  fun f() =>
    let x: String ref = String
    {(): String ref => x} val
actor Main
  new create() => None")))
  (should (member "this parameter must be sendable (iso, val or tag)"
                  (shanks-check-tests-errors "
primitive P
  fun f() =>
    let x: String ref = String
    object
      be apply() => x
    end
actor Main
  new create() => None")))
  ;; An actor's field initialisers run in its constructor.
  (should (null (shanks-check-tests-errors "
class Cell
actor Main
  new create() =>
    let a = object
      let r: Cell ref = Cell
      be show() => None
    end"))))

(ert-deftest shanks-check-field-through-tag ()
  (should (member "can't read a field through Class tag"
                  (shanks-check-tests-errors "
class Class
  let n: U32 = 0
  fun apply(): U32 =>
    let c: Class tag = Class
    c.n
actor Main
  new create() => None"))))

(ert-deftest shanks-check-annotation-placement ()
  (should (equal (shanks-check-tests-errors "
actor A
  be \\inline\\ foo() => None
actor Main
  new create() => None")
                 '("an 'inline' annotation can only appear on a fun declaration")))
  (should (equal (shanks-check-tests-errors "
trait \\c_api\\ Foo
actor Main
  new create() => None")
                 '("traits and interfaces cannot be exported")))
  (should (null (shanks-check-tests-errors "
struct \\packed\\ S
class \\nosupertype\\ C
  fun \\inline\\ f() => None
actor Main
  new create() => None"))))

(ert-deftest shanks-check-then-clause-jumps ()
  ;; A jump out through a then clause can't leave consumed what outlives
  ;; it.
  (should (member "a then clause that this return passes through consumes 'i.c'"
                  (shanks-check-tests-errors "
class Inner
  var c: String = String
primitive Use
  fun apply(x: String) => None
primitive P
  fun f(i: Inner, b: Bool) =>
    try
      if b then return end
    then
      Use(consume i.c)
    end
actor Main
  new create() => None")))
  (should (member "a then clause that this break passes through consumes 'y'"
                  (shanks-check-tests-errors "
primitive Use
  fun apply(x: String) => None
primitive P
  fun f(c: Bool) =>
    var y = String
    while c do
      try
        if c then break end
      then
        Use(consume y)
      end
      y = String
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-repeat-condition-after-continue ()
  ;; A repeat loop's condition is reached from each continue too.
  (should (member "can't use an undefined variable in an expression"
                  (shanks-check-tests-errors "
primitive P
  fun g(d: Bool): String =>
    var y: String
    let r = repeat
      if d then continue end
      y = String
      break U32
    until (break U32) else
      return String
    end
    y
actor Main
  new create() => None")))
  ;; A continue reaches the else clause (None, if none is written),
  ;; which sees only what was defined before the loop (ponyc's
  ;; refer_repeat), so y may be undefined after it ...
  (should (member "can't use an undefined variable in an expression"
                  (shanks-check-tests-errors "
primitive P
  fun g(d: Bool): String =>
    var y: String
    repeat
      y = String
      if d then continue end
    until y.size() < 3 end
    y
actor Main
  new create() => None")))
  ;; ... unless the else clause defines it too.
  (should (null (shanks-check-tests-errors "
primitive P
  fun g(d: Bool): String =>
    var y: String
    repeat
      y = String
      if d then continue end
    until y.size() < 3 else y = String end
    y
actor Main
  new create() => None"))))

(ert-deftest shanks-check-try-in-loop-reassign ()
  (should (member "can't reassign to a consumed identifier in a try expression unless it is reassigned in the same expression"
                  (shanks-check-tests-errors "
primitive Sink
  fun apply(s: String iso) => None
primitive P
  fun f(c: Bool) =>
    var s: String iso = recover String end
    try
      while c do
        Sink(consume s)
        s = recover String end
        error
      end
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-then-clause-on-exits ()
  ;; An error leaving through a then clause carries what it consumes.
  (should (member "can't use a consumed local or field in an expression"
                  (shanks-check-tests-errors "
class iso C
  fun ref touch() => None
primitive Sink
  fun apply(c: C) => None
primitive Q
  fun apply() ? => error
primitive P
  fun f() =>
    let x = C
    try
      try
        Q()?
      else
        error
      then
        Sink(consume x)
      end
    else
      x.touch()
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-try-else-in-loop-reassign ()
  ;; The rule for a try in a loop covers its else clause too.
  (should (member "can't reassign to a consumed identifier in a try expression unless it is reassigned in the same expression"
                  (shanks-check-tests-errors "
class iso C
primitive Q
  fun apply(c: C): C ? => error
primitive P
  fun f(b: Bool) =>
    var x = C
    while b do
      try
        x = Q(consume x)?
      else
        x = C
      end
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-named-argument-clash ()
  (should (member "named argument is already supplied"
                  (shanks-check-tests-errors "
class Target
  fun f(a: U32, b: U32) => None
primitive P
  fun g(t: Target) => t.f(1 where b = 2, a = 3)
actor Main
  new create() => None"))))

(ert-deftest shanks-check-constraint-cycles ()
  (should (equal (shanks-check-tests-errors "
class C[A: (B | None), B: (A | None)]
actor Main
  new create() => None")
                 '("type parameter 'A' can't appear directly in its own constraint"
                   "type parameter 'B' can't appear directly in its own constraint")))
  ;; Bare chains are followed, and a cycle of them has no constraint;
  ;; inside a nominal type's arguments is fine.
  (should (null (shanks-check-tests-errors "
class G[A: B, B: A]
class Box[X]
type W[X] is (Box[X] | None)
type V[X] is (W[X] | U32)
class H[B: V[B]]
actor Main
  new create() => None"))))

(ert-deftest shanks-check-tuple-call ()
  (should (member "lookup on a tuple must take the form _X"
                  (shanks-check-tests-errors "
primitive P
  fun f(t: (U32, U32)) => t(U32)
actor Main
  new create() => None"))))

(ert-deftest shanks-check-embed-fields ()
  (should (member "embedded fields cannot be tag"
                  (shanks-check-tests-errors "
class C
  new tag create() => None
type TagC is C tag
class Holder
  embed c: TagC = C
  new create() => None
actor Main
  new create() => None")))
  (should (member "embedded fields can't be recursive"
                  (shanks-check-tests-errors "
class A
  embed b: B = B
  new create() => None
class B
  embed a: A = A
  new create() => None
actor Main
  new create() => None"))))

(ert-deftest shanks-check-export-alias ()
  (should (equal (shanks-check-tests-errors "
class Foo
type \\c_api\\ F is Foo
type \\c_api\\ G is (Foo | None)
actor Main
  new create() => None")
                 '("only type aliases for a single concrete type can be exported"))))

(ert-deftest shanks-check-try-never-errors ()
  ;; Judged by what is written: a partial call to the method itself, or
  ;; an error that can't be reached, still counts.
  (should (member "try expression never results in an error"
                  (shanks-check-tests-errors "
primitive P
  fun f() =>
    try None end
actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
primitive P
  fun f(n: U32): U32 ? =>
    if true then error end
    try f(n)? else error end
  fun g() =>
    try
      repeat None until true else error end
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-literal-chain ()
  (should (member "can't do method chaining on a literal number"
                  (shanks-check-tests-errors "
primitive P
  fun f(): U32 => (1 + 2).>add(1)
actor Main
  new create() => None"))))

(ert-deftest shanks-check-untyped-lambda-params ()
  (should (member "a lambda parameter must specify a type or be inferable from context"
                  (shanks-check-tests-errors "
primitive P
  fun f() =>
    {(x: U32, y): U32 => x}
    None
actor Main
  new create() => None")))
  (should (member "a lambda parameter must specify a type or be inferable from context"
                  (shanks-check-tests-errors "
class C[X]
  fun f() =>
    let l: X = {(x) => x}
actor Main
  new create() => None"))))

(ert-deftest shanks-check-declaration-value-used ()
  (should (member "the left side is undefined but its value is used"
                  (shanks-check-tests-errors "
primitive P
  fun f(): U32 =>
    var c: U32 = 3
actor Main
  new create() => None"))))

(ert-deftest shanks-check-embed-assignment ()
  ;; An embedded field is made in place, by a constructor.
  (should (member "an embedded field must be assigned using a constructor"
                  (shanks-check-tests-errors "
class Inner
  new create() => None
class Foo
  embed _a: Inner
  new create() =>
    let a = Inner
    _a = a
actor Main
  new create() => None")))
  (should (null (shanks-check-tests-errors "
class Inner
  new create() => None
class Foo
  embed _a: Inner
  embed _b: Inner
  embed _c: Inner
  new create(b: Bool) =>
    _a = if b then Inner else Inner.create() end
    _b = _b.create()
    _c = repeat break Inner until b else Inner end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-consume-consumed ()
  ;; Consuming a local consumed on every path leaves ponyc nothing to
  ;; consume; one consumed on some paths only is its verify pass's.
  (let ((builtin (concat shanks-check-tests-builtin "
class iso C
  new iso create() => None
primitive Sink
  fun apply(c: C iso) => None
")))
    (cl-flet ((errs (src) (mapcar (lambda (e) (nth 2 e)) (shanks-check-source src builtin))))
      (should (equal (errs "
primitive P
  fun f(c: C iso) =>
    Sink(consume c)
    Sink(consume c)")
                     '("can't use a consumed local or field in an expression"
                       "consume must take 'this', a local, or a parameter")))
      (should (equal (errs "
primitive P
  fun f(c: C iso, b: Bool) =>
    if b then Sink(consume c) end
    Sink(consume c)")
                     '("can't use a consumed local or field in an expression"))))))

(ert-deftest shanks-check-struct-capture ()
  (should (member "this capture cannot match, since the type S tag is a struct and lacks a type descriptor"
                  (shanks-check-tests-errors "
struct S
primitive P
  fun f(x: Any tag) =>
    match x
    | let s: S tag => None
    end
actor Main
  new create() => None"))))

(ert-deftest shanks-check-cast-capabilities ()
  ;; A cast takes the value itself, not a second reference to it.
  (should (null (shanks-check-tests-errors "
class iso C
primitive P
  fun f(x: (C iso | None)) ? =>
    (consume x) as C iso
  fun g(x: (C iso | None)) ? =>
    x as C iso
actor Main
  new create() => None")))
  (should (member "this capture violates capabilities"
                  (shanks-check-tests-errors "
class C
primitive P
  fun f(x: (C box | None)) ? =>
    x as C ref
actor Main
  new create() => None"))))

(ert-deftest shanks-check-write-in-readonly-method ()
  (should (equal (shanks-check-tests-errors "
class Inner
  var x: U32 = 0
class Outer
  let inner: Inner = Inner
  var n: U32 = 0
  fun f() => inner.x = 1
  fun val g() => n = 1
actor Main
  new create() => None")
                 '("cannot write to a field in a box function"
                   "cannot write to a field in a val function"))))

(ert-deftest shanks-check-dontcare-declaration-read ()
  (should (equal (shanks-check-tests-errors "
primitive P
  fun f(): U32 => (var _: U32)
actor Main
  new create() => None")
                 '("can't read from '_'"))))

(ert-deftest shanks-check-capture-unset-field ()
  ;; An object literal's field initialiser would capture the field; in a
  ;; lambda ponyc reports reading it.
  (should (equal (shanks-check-tests-errors "
actor A
  let _k: U32
  new create() =>
    let a = object
      let n: U32 = _k
    end
    _k = 1
actor Main
  new create() => None")
                 '("can't capture field \"_k\" before it's initialized"))))

(ert-deftest shanks-check-undefined-or-consumed-read ()
  ;; Undefined on some paths and consumed on others is consumed.
  (let ((builtin (concat shanks-check-tests-builtin "
class iso K
  new iso create() => None
  fun box touch() => None
primitive Sink
  fun apply(k: K iso) => None
")))
    (should (equal (mapcar (lambda (e) (nth 2 e)) (shanks-check-source "
primitive P
  fun f(c: Bool) =>
    var k: K iso
    if c then
      k = K
      Sink(consume k)
    end
    k.touch()
    k = K" builtin))
                   '("can't use a consumed local or field in an expression")))))

(ert-deftest shanks-check-operator-methods ()
  ;; Every binary operator has the method ponyc's sugar pass calls, in
  ;; the rules file as in the interpreter: a row lost or missing (as >=
  ;; and the partial operators were) shows up here.
  (require 'shanks-runtime)
  (should (null (cl-set-exclusive-or
                 (mapcar (lambda (r) (cons (car r) (cadr r)))
                         (shanks-check--table-rows 'operator-methods))
                 shanks--operator-methods
                 :test #'equal)))
  ;; 31 operators (with and, or and xor), and +? -? *? /? %? %%?.
  (should (= (length shanks--operator-methods) 37)))

(ert-deftest shanks-check-partial-operators ()
  ;; A partial operator, as +?, calls a method that may raise an error,
  ;; its ? being the call's.
  (let ((builtin (concat shanks-check-tests-builtin "
primitive U8
  new create(a: U8 = 0) => compile_intrinsic
  fun add_partial(y: U8): U8 ? => compile_intrinsic
  fun div_partial(y: U8): U8 ? => compile_intrinsic
")))
    (cl-flet ((errs (src) (mapcar (lambda (e) (nth 2 e)) (shanks-check-source src builtin))))
      (should (null (errs "
primitive P
  fun f(): U8 ? => U8(2) +? 1
  fun g(): U8 => try U8(200) +? 100 else 0 end
  fun h(): U8 => try (U8(7) /? 0) else 0 end")))
      (should (equal (errs "
primitive P
  fun g(): U8 => U8(7) /? 0")
                     '("function signature is not marked as partial but the function body can raise an error"))))))

(ert-deftest shanks-check-bad-named-argument ()
  ;; A named argument that names no parameter, and the arguments'
  ;; own errors too.
  (should (equal (shanks-check-tests-errors "
primitive M
  fun m(a: U32) => None
primitive P
  fun apply(s: String) =>
    M.m(s.nope() where d = 2)")
                 '("not a parameter name" "couldn't find 'nope' in 'String'"))))

(ert-deftest shanks-check-field-consumed-on-error-path ()
  ;; A try in a constructor that catches an error raised after a field
  ;; is consumed goes on with the field unset; one raised after the
  ;; field has its new value doesn't.
  (let ((builtin (concat shanks-check-tests-builtin "
class iso C
  new iso create() => None
primitive Q
  fun apply(c: C iso): C iso^ ? => error
")))
    (cl-flet ((errs (src) (mapcar (lambda (e) (nth 2 e)) (shanks-check-source src builtin))))
      (should (equal (errs "
actor A
  var c: C iso
  new create() =>
    c = C
    try c = Q(consume c)? end")
                     ;; ponyc doesn't count the field unset here: its verify
                     ;; pass's error is the only one it gives.
                     '("field left undefined in constructor"
                       "constructor with undefined fields is here"
                       "can't reassign to a consumed field in an expression if there is a partial call involved")))
      (should (null (errs "
actor A
  var c: C iso
  new create() =>
    c = C
    try
      c = consume c
      error
    end"))))))

(ert-deftest shanks-check-spare-arguments ()
  ;; Arguments that fill no parameter are checked all the same.
  (should (equal (shanks-check-tests-errors "
primitive M
  fun m(a: U32) => None
primitive P
  fun apply(s: String) =>
    M.m(1, s.nope())")
                 '("too many arguments" "couldn't find 'nope' in 'String'")))
  (should (equal (shanks-check-tests-errors "
primitive M
  fun m(a: U32, c: U32) => None
primitive P
  fun apply(s: String) =>
    M.m(1 where c = 2, c = s.nope())")
                 '("named argument is already supplied" "couldn't find 'nope' in 'String'")))
  ;; a(i) = v passes v as value.
  (should (equal (shanks-check-tests-errors "
primitive M
  fun update(i: U32, v: U32) => None
primitive P
  fun apply() =>
    M(1) = 2")
                 '("cannot use sugar, update() has no parameter named \"value\""))))

(ert-deftest shanks-check-lambda-field-capture-message ()
  ;; A lambda made in a constructor reading a field not yet set: ponyc
  ;; reports the read, unless an inner scope of the lambda declares a
  ;; local of that name, which leaves the name to its capture scan.
  (let ((src (lambda (body) (format "
class Foo
  let x: U32
  new create(c: Bool) =>
    let f = {(): U32 => %s}
    x = 1" body))))
    (should (equal (shanks-check-tests-errors (funcall src "if c then let x: U32 = 1; x end; x"))
                   '("can't capture field \"x\" before it's initialized")))
    (should (equal (shanks-check-tests-errors (funcall src "let y: U32 = x; let x: U32 = 1; y"))
                   '("can't use an undefined variable in an expression")))))

(ert-deftest shanks-check-local-lambda-type-arguments ()
  ;; f[A](x), f a local: f.apply[A](x), as ponyc reads it.
  (should (null (shanks-check-tests-errors "
primitive P
  fun apply(): U32 =>
    let f = {[A](x: A): A => x}
    f[U32](1)"))))

(ert-deftest shanks-check-tuple-capability ()
  ;; A tuple's capability, as an empty interface's subtype, is derived
  ;; from its elements' (ponyc 0.78.2's tuple_cap_and_eph): iso and val
  ;; give iso, trn and box ref, tag and tag val.
  (let ((builtin (concat shanks-check-tests-builtin "
interface Any
class C
")))
    (cl-flet ((errs (src) (mapcar (lambda (e) (nth 2 e)) (shanks-check-source src builtin))))
      (should (null (errs "
primitive P
  fun a(x: (C iso, C val)) => let y: Any iso = consume x
  fun b(x: (C trn, C box)) => let y: Any ref = consume x
  fun c(x: (C tag, C tag)) => let y: Any val = consume x")))
      (should (equal (errs "
primitive P
  fun a(x: (C ref, C val)) => let y: Any val = consume x")
                     '("right side must be a subtype of left side"))))))

(ert-deftest shanks-check-box-constraint ()
  ;; As ponyc 0.78.2, a type argument that is a subtype of its
  ;; constraint meets it: a ref meets a box constraint.
  (should (null (shanks-check-tests-errors "
class C
primitive P
  fun f[A: C box](x: A) => None
  fun g(c: C ref) => f[C ref](c)"))))

(ert-deftest shanks-check-type-parameter-lower-bound ()
  ;; A type is a type parameter's subtype when the parameter's
  ;; constraint, as an iftype narrows it, is a concrete type it is a
  ;; subtype of: ponyc's typeparam_lower.
  (let ((builtin (concat shanks-check-tests-builtin "
primitive F64
  new create(a: F64 = 0) => compile_intrinsic
primitive I64
  new create(a: I64 = 0) => compile_intrinsic
")))
    (should (null (mapcar (lambda (e) (nth 2 e)) (shanks-check-source "
type Nums is (F64 | I64)
primitive Helper
  fun test[J: Nums val](): J ? =>
    iftype J <: F64 val then return F64(0)
    elseif J <: I64 val then return I64(0)
    end
    error" builtin))))))

(ert-deftest shanks-check-receiver-recovery-array-argument ()
  ;; An iso receiver calling a box method is recovered when the
  ;; arguments are sendable as their parameters make them: an array
  ;; literal for an Array val is made in a recover iso.
  (let ((builtin (concat shanks-check-tests-builtin "
primitive U8
  new create(a: U8 = 0) => compile_intrinsic
class Array[A]
  new create(len: U32 = 0) => None
  fun ref push(a: A) => None
")))
    (should (null (mapcar (lambda (e) (nth 2 e)) (shanks-check-source "
class Callable
  fun apply(x: Array[U8] val) => None
primitive Foo
  fun apply() =>
    let f = Callable
    f(where x = [as U8: 1])" builtin))))))

(ert-deftest shanks-check-auto-recovery-0.78.2 ()
  ;; As ponyc 0.78.2: a box constructor's value recovers to val; a
  ;; constructor's value isn't recovered to a union (an iso stays iso, so
  ;; it may be written into an iso's field).
  (should (null (shanks-check-tests-errors "
class A
  new box create() => None
primitive P
  fun f() => let a: A val = A")))
  (should (null (shanks-check-tests-errors "
class A
  new iso create() => None
class B
  var f: (A | None) = None
  new iso create() => None
primitive P
  fun g() =>
    let l = B
    l.f = A"))))

(ert-deftest shanks-check-array-element-by-literals ()
  ;; [8] where (Array[String] | Array[I32]) is wanted: I32, the one
  ;; element type the literal can be.
  (let ((builtin (concat shanks-check-tests-builtin "
primitive I32
  new create(a: I32 = 0) => compile_intrinsic
class Array[A]
  new create(len: U32 = 0) => None
  fun ref push(a: A) => None
")))
    (should (null (mapcar (lambda (e) (nth 2 e)) (shanks-check-source "
class Foo
  fun run() => test([8])
  fun test(a: (Array[String] | Array[I32])): Bool => true" builtin))))))

(ert-deftest shanks-check-identifier-names ()
  ;; ponyc's check_id, for method parameters and local declarations;
  ;; lambda parameters may be _ and captures may name fields.
  (should (equal (shanks-check-tests-errors "
class Foo
  var _f: U8 = 0
  fun foo(_x: U8, y__z: U8, w_: U8, ok': U8) =>
    let A1 = 1
    let ok2' = 2
    let _ = 3
    let f = {(_: U8)(_f) => None}")
                 '("parameter name \"_x\" cannot start with underscores"
                   "parameter name \"y__z\" cannot contain double underscores"
                   "parameter name \"w_\" cannot have a trailing underscore"
                   "local variable name \"A1\" must start a-z"))))

(ert-deftest shanks-check-sugar-captures-and-ifdefs ()
  ;; ponyc's sugar pass: match captures, and ifdef conditions that can
  ;; never hold or always hold, nested ones with those around them.
  (should (equal (shanks-check-tests-errors "
class Foo
  fun f(a: U32) =>
    match a
    | var x: U32 => 1
    | let y => 2
    | (let z: U8, let w: (U8, U8)) => 3
    end
  fun g() =>
    ifdef windows then
      ifdef linux then 3 end
      ifdef windows then 4 end
    end
    ifdef posix and not osx then 5 end
    ifdef \"foo\" or not \"foo\" then 6 end")
                 '("match captures may not be declared with `var`, use `let`"
                   "capture types cannot be inferred, please specify type of y"
                   "can't capture a tuple, change this into a tuple of capture expressions"
                   "ifdef condition will never be true"
                   "ifdef condition is always true"
                   "ifdef condition is always true"))))

(ert-deftest shanks-check-overloaded-methods ()
  ;; ponyc's scope pass: methods of one name need guards on all but the
  ;; default, and must be of one kind.
  (should (equal (shanks-check-tests-errors "
class Foo
  fun foo() => None
  fun foo(a: None) => None")
                 '("can't reuse name 'foo'")))
  (should (equal (shanks-check-tests-errors "
actor Foo[A: Any val]
  be bar() => None
  fun bar() iftype A <: Foo[A] val => None
  fun baz() iftype A <: Foo[A] val => None
  fun baz() iftype A <: Foo[A] val => None
  fun qux() => None
  fun qux() iftype A <: Foo[A] val => None
  fun qux() => None")
                 '("can't mix method kinds in overloaded 'bar'"
                   "overloaded 'baz' has no default method (without a guard)"
                   "duplicate default for overloaded 'qux'"))))

(ert-deftest shanks-check-ffi-declarations ()
  ;; ponyc's declared_ffi: a call needs a declaration, whose parameters
  ;; its arguments fit; of declarations guarded for different builds,
  ;; the one whose guard can hold where the call is.
  (should (equal (shanks-check-tests-errors "
use @f[U32](a: Bool, b: U32)
use @g[(U32, U32)]()
use @v[None](a: U32, ...)
use @h[U32](a: U32) if windows
use @h[U32](a: Bool) if not windows
class Foo
  fun m(x: U32) =>
    @f(true, x)
    @f(true, false)
    @f(true)
    @f(true, x, x)
    @g()
    @v(x, x, true)
    @nope()
    ifdef windows then @h(x) else @h(true) end")
                 '("argument not a assignable to parameter"
                   "too few arguments"
                   "too many arguments"
                   "an FFI function cannot return a tuple"
                   "An FFI call needs a declaration"))))

(ert-deftest shanks-check-unused-literals ()
  ;; A literal whose value isn't used is never given a type: one in a
  ;; sequence but last, or a fun's body when its result is None (ponyc
  ;; puts None after it); a constructor's or behaviour's literal body
  ;; must fit its type.
  (should (equal (mapcar #'cadr (shanks-check-source "
class Foo
  new create() => 3
actor A
  be b() => 4
primitive P
  fun f() => 5
  fun g(): None => 6
  fun h(): U32 => 7; 8
  fun i(): U32 => 9
" (concat shanks-check-tests-builtin "\nprimitive U32\n")))
                 '(3 5 7 8 9))))

(ert-deftest shanks-check-schanks-findings ()
  ;; Cases schanks found that ponyc rejects or accepts and Shanks
  ;; didn't: an empty match, a field the added constructor leaves
  ;; undefined, an undefined type in a constraint; and a call through a
  ;; type parameter constrained by a lambda type.
  (should (equal (shanks-check-tests-errors "
class C1
  fun f(x: U32): U32 =>
    match x
    end")
                 '("match must have at least one case")))
  (should (equal (shanks-check-tests-errors "
class C5
  let x: U32")
                 '("field left undefined in constructor" "constructor with undefined fields is here")))
  (should (equal (shanks-check-tests-errors "
class C4[A: Undefined]
class C8
  fun f[B: (Nope | C8)]() => None")
                 '("can't find definition of 'Undefined'" "can't find definition of 'Nope'")))
  (should (null (shanks-check-tests-errors "
class C6[F: {(U32): U32} #read]
  fun g(f: F): U32 => f(1)"))))

(ert-deftest shanks-check-schanks-findings-2 ()
  ;; More of ponyc's checks that schanks found missing: addressof only
  ;; as an FFI argument; value patterns that can't be compared; two
  ;; literals compared; a then clause that is a literal.
  (should (equal (shanks-check-tests-errors "
use @f[None](p: U32)
class Foo
  fun m(x: U32) =>
    var y: U32 = x
    @f(addressof y)
    addressof y")
                 '("the addressof operator can only be used for FFI arguments")))
  (should (equal (shanks-check-tests-errors "
class Foo
  fun m(x: U32): U32 =>
    match x
    | {(): U32 => 1} => 1
    | @{(): U32 => 1} => 2
    | x~add(1) => 3
    else 4 end")
                 '("this pattern can never match"
                   "a match pattern cannot have a bare type"
                   "couldn't find 'eq' in anonymous type")))
  (should (equal (shanks-check-tests-errors "
class Foo
  fun m(): Bool => 1 == 2
  fun n(): U32 => try 1 else 2 then 3 end")
                 '("Cannot infer operand type" "Cannot infer type of unused literal"))))

(ert-deftest shanks-check-main-create ()
  ;; ponyc's verify_main_create: Main's create is a constructor of no
  ;; type parameters taking a single Env.
  (let ((builtin (concat shanks-check-tests-builtin "\nclass val Env\n")))
    (dolist (case '(("actor Main\n  fun create(env: Env) => None"
                     "the create method of the Main actor must be a constructor")
                    ("actor Main\n  new create[A](env: Env) => None"
                     "the create constructor of the Main actor must not take type parameters")
                    ("actor Main\n  new create(env: Env, x: U32) => None"
                     "the create constructor of the Main actor must take only a single Env parameter")
                    ("actor Main\n  new create(env: U32) => None" "must be of type Env")
                    ("actor Main"
                     "The Main actor must have a create constructor which takes only a single Env parameter")
                    ("actor Main\n  new create(env: Env) => None")))
      (should (equal (mapcar (lambda (e) (nth 2 e)) (shanks-check-source (car case) builtin))
                     (cdr case))))))

(ert-deftest shanks-check-addressof-targets ()
  ;; ponyc's expr_addressof: only a var local or field, or a method.
  (should (equal (shanks-check-tests-errors "
use @f[None](p: U32)
class Foo
  let lf: U32 = 0
  var vf: U32 = 0
  fun m(p: U32) =>
    let l: U32 = 0
    var v: U32 = 0
    @f(addressof v)
    @f(addressof vf)
    @f(addressof l)
    @f(addressof p)
    @f(addressof lf)
    @f(addressof U32(0))")
                 '("can't take the address of a let local"
                   "can't take the address of a function parameter"
                   "can't take the address of a let field"
                   "can only take the address of a local, field or method"))))

(ert-deftest shanks-check-specialisation-types ()
  ;; ponyc's verify pass: a specialisation's type parameter constraints
  ;; and parameter types are the default's, and its result a subtype.
  (dolist (case '(("fun foo(x: U32): None => None\n  fun foo(x: Bool): None iftype A <: Bar => None"
                   "specialization parameter type does not match the default")
                  ("fun foo(): U32 => U32(0)\n  fun foo(): Bool iftype A <: Bar => true"
                   "specialization return type is not a subtype of the default return type")
                  ("fun foo[B: Bar](): None => None\n  fun foo[B: Baz](): None iftype A <: Bar => None"
                   "specialization type parameter constraint does not match the default")
                  ("fun foo(x: U32): U32 => x\n  fun foo(x: U32): U32 iftype A <: Bar => x")))
    (should (equal (shanks-check-tests-errors
                    (concat "trait val Bar\ntrait val Baz\nclass Foo[A: Any val]\n  " (car case)))
                   (cdr case)))))

(ert-deftest shanks-check-provides-list ()
  ;; ponyc's expr_provides: a type's own methods must stand in for
  ;; those of what it provides.
  (should (equal (shanks-check-tests-errors "
trait A
trait B
trait T1
  fun f(x: A)
trait T2 is T1
  fun f(x: B)")
                 '("type does not implement its provides list")))
  (should (null (shanks-check-tests-errors "
trait A
trait T1
  fun f(x: A): A
trait T2 is T1
  fun f(x: A): A"))))

(ert-deftest shanks-check-literal-inference ()
  ;; ponyc's literal inference: a union of more than one number type is
  ;; ambiguous, an intersection of two none; identity between two
  ;; literals, a literal partly applied or matched on have no type.
  (let ((builtin (concat shanks-check-tests-builtin "\nprimitive U8\nprimitive U32\n")))
    (dolist (case '(("let x: (U8 | U32) = 17" "could not infer literal type, ambiguous union")
                    ("let x: (U8 & U32) = 17" "could not infer literal type, no valid types found")
                    ("let x: (U8 | None) = 17")
                    ("2 is 3" "Cannot infer type of operands")
                    ("1~add(1)" "can't do partial application on a literal number")
                    ("match 8 | U8 => None end" "cannot infer type for literal match expression")))
      (should (equal (mapcar (lambda (e) (nth 2 e))
                             (shanks-check-source (concat "class Foo\n  fun f() =>\n    " (car case)) builtin))
                     (cdr case))))))

(ert-deftest shanks-check-bare-methods ()
  ;; ponyc's bare method checks: no call on an abstract type, no
  ;; arguments when partly applied, and no bare lambda type as a type
  ;; argument.
  (should (equal (shanks-check-tests-errors "
interface I
  fun @foo()
class Foo
  fun @bar(x: U32) => None
  fun g[A]() => None
  fun m(i: I) =>
    I.foo()
    let x = this~bar(1)
    g[@{()}]()")
                 '("a bare method cannot be called on an abstract type reference"
                   "the partial application of a bare method cannot take arguments"
                   "a bare type cannot be used as a type argument"))))
