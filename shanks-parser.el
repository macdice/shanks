;;; shanks-parser.el --- Parser for the Pony programming language  -*- lexical-binding: t -*-

;;; Commentary:

;; Pony's parser.  shanks-grammar.el parses a file's tokens (from
;; shanks-lexer.el) with ponyc's grammar, pony-0.78.2.grammar, into
;; ponyc's own tree; this file turns that tree into Shanks's, described
;; below, one function for each of ponyc's node kinds, and returns a
;; `shanks-module'.  It also makes the checks of ponyc's syntax pass
;; that Shanks makes at all: operators mixed without parentheses,
;; semicolons, and the like, with ponyc's messages.
;;
;; Expression ASTs are lists whose car is a tag:
;;
;;   (seq E...)                     sequence; value is the last E
;;   (lit V)                        number literal (untyped) or Bool
;;   (str S)                        string literal (unibyte S)
;;   (this) (dontcare) (loc LINE)
;;   (ref NAME)                     local variable or field
;;   (typeref TYPE)                 a type used as a value
;;   (dot E NAME TARGS)             E.NAME
;;   (call F ARGS NAMED)            F(ARGS where NAMED); NAMED is an alist
;;   (chain E NAME TARGS ARGS NAMED)   E.>NAME(ARGS)
;;   (papp E NAME TARGS ARGS NAMED)    E~NAME(ARGS)
;;   (tuple E...) (array TYPE E...)
;;   (binop OP A B) (unop OP E) (as E TYPE)
;;   (assign LHS RHS) (let NAME TYPE) (var NAME TYPE)
;;   (if ((COND . BODY)...) ELSE) (ifdef COND THEN ELSE)
;;   (while COND BODY ELSE) (repeat BODY COND ELSE)
;;   (for PATTERN ITER BODY ELSE)
;;   (match SUBJECT ((PATTERN GUARD BODY)...) ELSE)
;;   (try BODY ELSE THEN) (recover BODY) (consume E)
;;   (return E) (break E) (continue) (error)
;;   (lambda PARAMS CAPTURES RET BODY)
;;   (object ENTITY) (ffi NAME ARGS RET), RET the return type written at the call or nil
;;
;; Types are lists too:
;;
;;   (nom NAME ARGS)  (union T...)  (isect T...)  (ttuple T...)
;;   (arrow LEFT RIGHT)  (thistype)  (cap NAME)  (lambdatype PARAMS RET)
;;
;; Pony gives all infix operators, `as' included, the same precedence,
;; reading them left to right, and rejects an expression that mixes two
;; different binary operators without parentheses.  So `x + y as U8' is
;; (x + y) as U8, as ponyc reads it.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'shanks-lexer)
(require 'shanks-grammar)

(cl-defstruct shanks-module
  uses entities file
  ffi)          ; FFI declarations: (NAME RET PARAM-TYPES VARIADIC PACKAGE LINE GUARD)

(cl-defstruct shanks-entity
  kind          ; class actor primitive trait interface struct type
  name          ; symbol
  tparams       ; list of (NAME CONSTRAINT DEFAULT)
  provides      ; list of types
  fields        ; list of (KIND NAME TYPE INIT)
  methods       ; hash table NAME -> shanks-method
  method-list   ; methods in source order
  alias         ; for `type X is T', the type T
  doc
  file
  package
  specialisations  ; methods with iftype guards, in source order
  linked
  line          ; where it is defined
  cap           ; its default reference capability, if written
  annotations)  ; such as nosupertype

(cl-defstruct shanks-method
  kind          ; fun be new
  name tparams params ret partial body entity doc guarded
  annotations   ; such as noalloc
  cache         ; run-time cache: resolved parameter types, when fixed
  bare          ; a bare method, fun @name: no receiver is constructed
  line          ; where it is defined
  cap)          ; its receiver capability, if written

;;; What the parser records about the trees it makes

(defvar shanks--toks nil "Token vector being parsed.")
(defvar shanks--file nil "Name of the file being parsed.")
(defvar shanks--package-aliases nil "Package aliases from `use' clauses.")
(defvar shanks--method-body nil "The TK_SEQ node of the method being converted.")
(defvar shanks--in-constraint nil
  "Whether the type being converted is in a type parameter's constraint or
an iftype's supertype, where capability sets may be written.")
(defvar shanks--ifdef-clauses nil
  "The TK_SEQ nodes that are clauses of the ifdef being converted.")
(defvar shanks--package nil "Name of the package being parsed.")
(defvar shanks--ffi-decls nil "The FFI declarations of the file being converted.")

(defvar shanks-node-lines (make-hash-table :test 'eq :weakness 'key)
  "Source lines of call nodes, for error messages and __loc defaults.")

(defvar shanks-intrinsics (make-hash-table :test 'eq :weakness 'key)
  "Nodes that stand for compile_intrinsic or compile_error: the interpreter
treats them as errors, the checker leaves them alone.")

(defvar shanks-lambda-tparams (make-hash-table :test 'eq :weakness 'key)
  "Type parameters of lambdas that have them.")

(defvar shanks-lambda-bare (make-hash-table :test 'eq :weakness 'key)
  "The lambda nodes written as bare lambdas, @{...}.")

(defvar shanks-node-hygienic (make-hash-table :test 'eq :weakness 'key)
  "The hidden names ponyc's sugar pass gives with bindings (sugar_with's
module_hygienic_id), by binding.")

(defvar shanks--hygienic 0
  "How many hidden names ponyc's sugar pass has given in the module
being converted, in its order: one for each for loop's iterator, each
with binding and each lambda type.")

(defvar shanks-module-number 1
  "ponyc's number for the module being converted, in its hidden names.
The checker's own programs are each the first module, $1.")

(defun shanks--hygienic-name ()
  "The next hidden name ponyc's sugar pass would give in this module."
  (prog1 (format "$%d$%d" shanks-module-number shanks--hygienic)
    (setq shanks--hygienic (1+ shanks--hygienic))))

(defvar shanks-node-annotations (make-hash-table :test 'eq :weakness 'key)
  "The annotations written on expression nodes, such as \\exhaustive\\ on
a match, as lists of symbols.")

(defvar shanks-partial-marks (make-hash-table :test 'eq :weakness 'key)
  "Calls and other expressions written with a `?' after them.")

(defvar shanks-field-lines (make-hash-table :test 'eq :weakness 'key)
  "Source lines of field declarations, (KIND NAME TYPE INIT) lists.")

(defvar shanks-statement-lines (make-hash-table :test 'eq :weakness 'key)
  "Source lines of the expressions that make up sequences: the places
where the debugger can stop.")

(defvar shanks-node-spans nil
  "When a hash table, the parser records in it the buffer positions of
each node it makes, as (START . END).  The editing support uses this to
find the expression at point.")

(defvar shanks-caps (make-hash-table :test 'eq :weakness 'key)
  "Reference capabilities written in the source, which the interpreter
ignores but the checker needs: map from a node (a type, or a recover,
consume, lambda or object expression) to (CAP . EPH).  CAP is a symbol
such as `iso' or `#read', or nil; EPH is `^', `!' or nil.  For a lambda
it is (RECEIVER-CAP OBJECT-CAP . PARTIAL).")

(defvar shanks--parenthesized (make-hash-table :test 'eq :weakness 'key)
  "Expressions and types written in parentheses, which may mix operators.")

(defvar shanks--uncalled (make-hash-table :test 'eq :weakness 'key)
  "Chains (a.>f) and partial applications (a~f) not yet given arguments.")

(defvar shanks-lambdatype-entities (make-hash-table :test 'eq :weakness 'key)
  "For each lambda type parsed, the interface it means, as ponyc's sugar
pass makes it: $lambdaN, with a fun apply of the parameters and result
written, generic in the type parameters in scope that it names.")

(defvar shanks--lambdatype-count 0
  "For naming a lambda type's interface when it has no position.")

(defvar shanks--scope-tparams nil
  "The type parameters in scope while a definition is converted, as
`shanks--typeparams' gives them: the type's, then the method's.")

(defvar shanks-object-entities (make-hash-table :test 'eq :weakness 'value)
  "The object literals parsed, by their names ($objectN), so that the
checker can find the type of this inside their methods.")

(defvar shanks-module-syntax-errors (make-hash-table :test 'eq :weakness 'key)
  "For each module parsed, syntax-pass errors that don't stop the check
of the rest, as (LINE MESSAGE): where an annotation in an expression
may not be, which ponyc reports with those on definitions that the
checker finds.")

(defvar shanks--deferred-errors nil
  "The errors gathered for `shanks-module-syntax-errors' while a module is
converted.")

(defvar shanks--soft-errors nil
  "While a parse tree is converted, (soft . ERRORS): the syntax-pass
errors found so far, newest first, as (LINE MESSAGE).  ponyc's syntax
pass reports every one it finds, so conversion goes on after each.")

(defvar shanks--converting nil
  "The node of ponyc's tree being converted, whose position a syntax
error noted now sorts by.")

(defun shanks--node-extent (n)
  "Where node N starts and ends, as token indexes, for ordering errors."
  (and (shanks-pn-p n)
       (let ((span (or (shanks-pn-span n)
                       (and (shanks-pn-tok n) (cons (shanks-pn-tok n) (shanks-pn-tok n))))))
         (and span (cons (car span) (cdr span))))))

(defun shanks--perror-before-p (a b)
  "Whether the noted error A, (INDEX LINE MSG EXTENT), comes before B:
by line, then by where its node starts, an enclosing node's first."
  (let ((la (or (nth 1 a) 0)) (lb (or (nth 1 b) 0))
        (xa (nth 3 a)) (xb (nth 3 b)))
    (cond ((/= la lb) (< la lb))
          ((and xa xb (/= (car xa) (car xb))) (< (car xa) (car xb)))
          ((and xa xb (/= (cdr xa) (cdr xb))) (> (cdr xa) (cdr xb)))
          (t nil))))

(defmacro shanks--at-node (n &rest body)
  "Run BODY with N as the node being converted."
  (declare (indent 1))
  `(let ((shanks--converting (or ,n shanks--converting))) ,@body))

(defun shanks--perror (line fmt &rest args)
  "Report the syntax error FMT ARGS, on LINE: noted, if a parse tree is
being converted (see `shanks--soft-errors'), else signalled.  Noted, it
returns nil."
  (let ((msg (apply #'format fmt args)))
    (if shanks--soft-errors
        (progn (setcdr shanks--soft-errors
                       (cons (list line msg (shanks--node-extent shanks--converting))
                             (cdr shanks--soft-errors)))
               nil)
      (signal 'shanks-syntax-error
              (list (format "%s:%d: %s" (or shanks--file "<input>") line msg) line msg)))))

(defun shanks--type-name-p (name)
  "Non-nil if NAME (a string) is spelt like a type: Foo or _Foo."
  (let ((case-fold-search nil))
    (string-match-p "\\`_?[A-Z]" name)))

(defun shanks--note-cap (node cap)
  "Record CAP for NODE, and return NODE."
  (when cap (puthash node cap shanks-caps))
  node)

;;; ponyc's tree

(defsubst shanks--pn-id (n) (and n (shanks-pn-id n)))

(defun shanks--kid (n i)
  "Child I of the node N, or nil if it is TK_NONE (or missing)."
  (let ((k (shanks-grammar-child n i)))
    (and k (not (eq (shanks-pn-id k) 'TK_NONE)) k)))

(defun shanks--kids (n)
  "N's children, or nil for TK_NONE or nil."
  (and n (not (eq (shanks-pn-id n) 'TK_NONE)) (shanks-pn-kids n)))

(defun shanks--tok-text (n)
  "The text of N's token: a name, a keyword, a string."
  (and n (shanks-pn-value n)))

(defun shanks--first-tok (n)
  "The index of the first token of N, as written."
  (let ((i (or (car (shanks-pn-outer n)) (car (shanks-pn-span n)) (shanks-pn-tok n))))
    (dolist (k (shanks-pn-kids n))
      (let ((j (shanks--first-tok k)))
        (when (and j (or (null i) (< j i))) (setq i j))))
    i))

(defun shanks--first-line (n)
  "The line of N's first token."
  (let ((i (shanks--first-tok n)))
    (if i (aref (aref shanks--toks i) 2) (shanks-pn-line n))))

(defun shanks--span (value n)
  "Note where VALUE, made from N, is in the source, and return VALUE: a
node keeps its innermost span, but (E) takes in the parentheses, and a
node whose first part came before its own (a.b, a + b) begins there."
  (when (and shanks-node-spans (consp value) (symbolp (car value)) n (shanks-pn-span n)
             (or (not (gethash value shanks-node-spans))
                 (gethash value shanks--parenthesized)))
    (let* ((span (or (and (gethash value shanks--parenthesized) (shanks-pn-outer n))
                     (shanks-pn-span n)))
           (beg (aref (aref shanks--toks (car span)) 4))
           (end (aref (aref shanks--toks (cdr span)) 5))
           (kids (cdr value)))
      (while (consp kids)
        (let ((s (and (consp (car kids)) (gethash (car kids) shanks-node-spans))))
          (when (and s (< (car s) beg)) (setq beg (car s))))
        (setq kids (cdr kids)))
      (puthash value (cons beg end) shanks-node-spans)))
  value)

;;; Building trees

(defun shanks--cap-eph (cap eph)
  "(CAP . EPH) as `shanks-caps' records them, from token texts, or nil."
  (and (or cap eph) (cons (and cap (intern cap)) (and eph (intern eph)))))

(defun shanks--split-provides (type)
  (if (eq (car type) 'isect) (cdr type) (list type)))

(defun shanks--type-infix (kind left right)
  "LEFT | RIGHT or LEFT & RIGHT: kept flat, (union A B C)."
  (if (and (eq (car-safe left) kind) (not (gethash left shanks--parenthesized)))
      (append left (list right))
    (list kind left right)))

(defun shanks--parenthesize (node)
  (when (consp node) (puthash node t shanks--parenthesized))
  node)

(defun shanks--ref (name)
  "A name used as a value: _, a type (spelt Foo), or a variable."
  (cond ((equal name "_") (list 'dontcare))
        ((shanks--type-name-p name) (list 'typeref (list 'nom (intern name) nil)))
        (t (list 'ref (intern name)))))

(defun shanks--dot (left name)
  (if (and (eq (car-safe left) 'ref)
           (member (symbol-name (cadr left)) shanks--package-aliases)
           (shanks--type-name-p name))
      ;; pkg.Type, where pkg is a `use' alias.
      (list 'typeref (list 'nom (intern (format "%s.%s" (cadr left) name)) nil))
    (list 'dot left (intern name) nil)))

(defun shanks--uncalled (node)
  (puthash node t shanks--uncalled)
  node)

(defun shanks--qualify (left targs line)
  "LEFT[TARGS]: type arguments for a method, or a type."
  (shanks-case left
    ((dot e name nil) (list 'dot e name targs))
    (((chain papp) e name nil . _) :if (gethash left shanks--uncalled)
     (shanks--uncalled (list (car left) e name targs nil nil)))
    ((ref name) (list 'dot (list 'this) name targs))
    ((typeref (nom name nil)) (list 'typeref (list 'nom name targs)))
    (((return break continue error) . _)
     (shanks--perror line "a receiver can't be an expression that jumps away with no value"))
    (_ (shanks--perror line "type arguments here are not supported"))))

(defun shanks--call (left args named partial line)
  (if (and (memq (car-safe left) '(chain papp)) (gethash left shanks--uncalled))
      (let ((node (list (car left) (nth 1 left) (nth 2 left) (nth 3 left) args named)))
        (when (and partial (eq (car left) 'chain)) (puthash node t shanks-partial-marks))
        node)
    (let ((node (list 'call left args named)))
      (puthash node line shanks-node-lines)
      (when partial (puthash node t shanks-partial-marks))
      node)))

(defun shanks--prefix (op e)
  (let ((op (intern op)))
    (if (and (eq op '-) (eq (car-safe e) 'lit) (numberp (cadr e)))
        (list 'lit (- (cadr e)))
      (list 'unop op e))))

(defun shanks--jump (kind value line)
  (shanks-case kind
    ("return" (list 'return value))
    ("break" (list 'break value))
    ("continue" (list 'continue))
    ("error" (list 'error))
    ("compile_intrinsic"
     (when value (shanks--perror line "a compile intrinsic must be the entire body"))
     (let ((node (list 'error))) (puthash node 'intrinsic shanks-intrinsics) node))
    ("compile_error" (let ((node (list 'error))) (puthash node 'compile-error shanks-intrinsics) node))))

(defun shanks--check-entity (kind api tparams type line)
  "ponyc's syntax-pass checks on an entity's head, with its messages.
KIND is the keyword, API the `@' of a C API, TPARAMS and TYPE the
type parameters and the `is' clause."
  (cond
   ((and (equal kind "type") (null type))
    (shanks--perror line "a type alias must specify a type"))
   ((and api (not (equal kind "actor")))
    (shanks--perror line (format "%s cannot specify C api"
                                 (if (equal kind "type") "type alias" kind))))
   ((and api tparams)
    (shanks--perror line "generic actor cannot specify C api"))))

(defun shanks--statement (e line block)
  "E, a statement on LINE; where BLOCK, a place the debugger can stop."
  (when (and block (consp e)) (puthash e line shanks-statement-lines))
  e)

(defun shanks--make-seq (exprs)
  (if (cdr exprs) (cons 'seq exprs) (car exprs)))

(defun shanks--seq-items (seq)
  "The statements of SEQ, a sequence from `shanks--make-seq' (or nil)."
  (cond ((null seq) nil)
        ((and (eq (car-safe seq) 'seq) (not (gethash seq shanks--parenthesized)))
         (cdr seq))
        (t (list seq))))

(defun shanks--match (subject cases else)
  "A match; a case without a body shares the body of the case after it."
  (let ((next-body nil) (result nil))
    (dolist (c (reverse cases))
      (if (nth 2 c)
          (setq next-body (nth 2 c))
        (setf (nth 2 c) (or next-body (list 'seq))))
      (push c result))
    (list 'match subject result else)))

(defun shanks--guard-fold (op guards)
  "(op (op G1 G2) G3)..."
  (let ((g (car guards)))
    (dolist (h (cdr guards) g) (setq g (list op g h)))))

(defun shanks--lambda (receiver-cap tparams params captures ret partial body object-cap)
  (let ((node (list 'lambda params captures ret body)))
    ;; (RECEIVER-CAP OBJECT-CAP . PARTIAL)
    (puthash node (cons (and receiver-cap (intern receiver-cap))
                        (cons (and object-cap (intern object-cap)) (and partial t)))
             shanks-caps)
    (when tparams (puthash node tparams shanks-lambda-tparams))
    node))

(defun shanks--set-members (entity fields methods)
  (setf (shanks-entity-fields entity) fields)
  (setf (shanks-entity-method-list entity) methods)
  (let ((table (make-hash-table :test 'eq)))
    (dolist (m methods)
      (let ((old (gethash (shanks-method-name m) table)))
        (if (shanks-method-guarded m)
            (push m (shanks-entity-specialisations entity))
          (when (or (null old) (shanks-method-guarded old))
            (puthash (shanks-method-name m) m table)))
        (when (and (null old) (shanks-method-guarded m))
          ;; Only specialised versions exist: keep one as the default.
          (puthash (shanks-method-name m) m table))))
    (setf (shanks-entity-specialisations entity)
          (nreverse (shanks-entity-specialisations entity)))
    (setf (shanks-entity-methods entity) table))
  entity)

;;; From ponyc's tree to Shanks's
;;
;; One function for each kind of thing: `shanks--expr' for expressions
;; and patterns, `shanks--type' for types, and the rest for the parts of
;; definitions.  Each follows the production in pony-0.78.2.grammar that
;; makes the node, for the order of its children.

(defconst shanks--infix-ops
  '(TK_AND TK_OR TK_XOR TK_PLUS TK_MINUS TK_MULTIPLY TK_DIVIDE TK_REM TK_MOD
    TK_PLUS_TILDE TK_MINUS_TILDE TK_MULTIPLY_TILDE TK_DIVIDE_TILDE TK_REM_TILDE TK_MOD_TILDE
    TK_LSHIFT TK_RSHIFT TK_LSHIFT_TILDE TK_RSHIFT_TILDE TK_IS TK_ISNT
    TK_EQ TK_NE TK_LT TK_LE TK_GE TK_GT
    TK_EQ_TILDE TK_NE_TILDE TK_LT_TILDE TK_LE_TILDE TK_GE_TILDE TK_GT_TILDE
    TK_UNIONTYPE TK_ISECTTYPE)
  "ponyc's infix operators (is_expr_infix), which can't be mixed.")

(defconst shanks--prefix-ops
  '(TK_NOT TK_ADDRESS TK_UNARY_MINUS TK_UNARY_MINUS_TILDE TK_DIGESTOF))

(defconst shanks--jumps
  '(TK_RETURN TK_BREAK TK_CONTINUE TK_ERROR TK_COMPILE_INTRINSIC TK_COMPILE_ERROR))

(defun shanks--check-infix (n)
  "As ponyc's syntax pass: an infix operator whose operand is another,
different, infix operator not in parentheses."
  (dolist (k (list (shanks-grammar-child n 0) (shanks-grammar-child n 1)))
    (when (and k (not (eq (shanks-pn-id k) (shanks-pn-id n)))
               (memq (shanks-pn-id k) shanks--infix-ops)
               (not (shanks-grammar-flag-p k 'AST_FLAG_IN_PARENS)))
      (shanks--perror (shanks-pn-line n) "Operator precedence is not supported. Parentheses required."))))

(defun shanks--annotations (n)
  "The names in N's annotation, as symbols."
  (let ((a (shanks-pn-ann n)))
    (and a (shanks--span (mapcar (lambda (k) (intern (shanks--tok-text k))) (shanks-pn-kids a)) a))))

;;; Sequences

(defun shanks--seq-1 (n block)
  "The TK_SEQ N, as a sequence; BLOCK is whether it is a body, whose
statements are places the debugger can stop."
  (let ((es nil) (prev nil))
    (dolist (k (shanks-pn-kids n))
      (when (eq (shanks-pn-id k) 'TK_COMPILE_ERROR)
        (shanks--check-compile-error k n))
      (when (eq (shanks-pn-id k) 'TK_COMPILE_INTRINSIC)
        (shanks--check-compile-intrinsic k n)))
    ;; As ponyc's syntax pass (syntax_return): nothing may follow a
    ;; return, break, continue or error, nor a parenthesised sequence
    ;; that ends with one.
    (let ((ks (cl-remove-if (lambda (k) (eq (shanks-pn-id k) 'TK_SEMI)) (shanks-pn-kids n))))
      (while (cdr ks)
        (when (shanks--ends-in-jump (car ks))
          (shanks--at-node (cadr ks)
            (shanks--perror (shanks-pn-line (cadr ks)) "Unreachable code")))
        (setq ks (cdr ks))))
    (dolist (k (shanks-pn-kids n))
      (if (eq (shanks-pn-id k) 'TK_SEMI)
          (if (shanks-grammar-flag-p k 'AST_FLAG_BAD_SEMI)
              (shanks--perror (shanks-pn-line k)
                              "Unexpected semicolon, only use to separate expressions on the same line")
            (setq prev k))
        (let* ((first (shanks--first-tok k))
               (line (if first (aref (aref shanks--toks first) 2) (shanks-pn-line k))))
          (push (shanks--statement (shanks--expr k) line block) es)
          ;; A statement with no `;' before it must start a line: said
          ;; of the statement, after its own errors, as ponyc's syntax
          ;; pass checks the flag at the end of the node's visit.
          (when (and (cdr es) (not (eq (shanks-pn-id prev) 'TK_SEMI)) first
                     (not (aref (aref shanks--toks first) 3)))
            (shanks--at-node k
              (shanks--perror line "Use a semi colon to separate expressions on the same line")))
          (setq prev k))))
    (shanks--span (shanks--make-seq (nreverse es)) n)))

(defun shanks--ends-in-jump (n)
  "Whether N is a return, break, continue or error, or a sequence whose
last expression is one, as ponyc's syntax pass climbs from a jump."
  (pcase (shanks-pn-id n)
    ((or 'TK_RETURN 'TK_BREAK 'TK_CONTINUE 'TK_ERROR) t)
    ('TK_SEQ (let ((last (car (last (cl-remove-if (lambda (k) (eq (shanks-pn-id k) 'TK_SEMI))
                                                  (shanks-pn-kids n))))))
               (and last (shanks--ends-in-jump last))))))

(defun shanks--check-compile-error (n seq)
  "As ponyc's syntax pass: the compile_error N, in the sequence SEQ, must
be the whole of an ifdef's clause, with a string for its reason."
  (let ((reason (shanks-grammar-child n 0)))
    (cond
     ((not (memq seq shanks--ifdef-clauses))
      (shanks--perror (shanks-pn-line n) "a compile error must be in an ifdef"))
     ((not (and reason (eq (shanks-pn-id reason) 'TK_SEQ)
                (eq (shanks-pn-id (car (shanks-pn-kids reason))) 'TK_STRING)))
      (shanks--perror (shanks-pn-line n)
                      "a compile error must have a string literal reason for the error"))
     ((or (cdr (shanks-pn-kids seq)) (cdr (shanks-pn-kids reason)))
      (shanks--perror (shanks-pn-line n) "a compile error must be the entire ifdef clause")))))

(defconst shanks--platform-flags
  '("bsd" "freebsd" "dragonfly" "openbsd" "linux" "osx" "windows" "posix"
    "x86" "arm" "lp64" "llp64" "ilp32" "native128" "debug" "bigendian"
    "littleendian" "runtimestats" "runtimestatsmessages")
  "The platform flags ponyc knows (os_is_target in platformfuns.c).")

(defun shanks--check-ifdef-cond (n context)
  "As ponyc's syntax pass (syntax_ifdef_cond): the condition N of an
ifdef or use guard, CONTEXT, is made of and, or, not, platform flags
and quoted user flags that aren't platform flags."
  (pcase (shanks-pn-id n)
    ((or 'TK_AND 'TK_OR 'TK_NOT 'TK_NONE)
     (dolist (k (shanks-pn-kids n)) (shanks--check-ifdef-cond k context)))
    ('TK_STRING
     (let ((name (shanks-pn-value n)))
       (when (member (downcase name) (append shanks--platform-flags
                                             '("ndebug" "unknown_os" "unknown_size")))
         (shanks--perror (shanks-pn-line n) "\"%s\" is not a valid user build flag" name))))
    ('TK_REFERENCE
     (let ((name (shanks--tok-text (car (shanks-pn-kids n)))))
       (unless (member name shanks--platform-flags)
         (shanks--perror (shanks-pn-line n) "\"%s\" is not a valid platform flag" name))))
    ('TK_SEQ
     (if (cdr (shanks-pn-kids n))
         (shanks--perror (shanks-pn-line n) "Sequence not allowed in %s" context)
       (dolist (k (shanks-pn-kids n)) (shanks--check-ifdef-cond k context))))
    (_ (shanks--perror (shanks-pn-line n) "Invalid %s" context))))

(defun shanks--check-compile-intrinsic (n seq)
  "As ponyc's syntax pass: the compile_intrinsic N, in the sequence SEQ,
is the whole of a method's body, but for a docstring before it."
  (let ((kids (shanks-pn-kids seq)))
    (unless (eq seq shanks--method-body)
      (shanks--perror (shanks-pn-line n) "a compile intrinsic must be a method body"))
    (when (eq (shanks-pn-id (car kids)) 'TK_STRING)
      (setq kids (cdr kids)))
    (unless (and (eq (car kids) n) (null (cdr kids)))
      (shanks--perror (shanks-pn-line n) "a compile intrinsic must be the entire body"))))

(defun shanks--check-ffi (n decl)
  "As ponyc's syntax pass (syntax_ffi): the FFI declaration (if DECL) or
call N gives one return type, no default arguments, no named arguments
and no `?'; in a declaration, ... comes last."
  (let* ((kids (shanks-pn-kids n))
         (none (lambda (k) (or (null k) (eq (shanks-pn-id k) 'TK_NONE))))
         (targs (nth 1 kids)) (args (nth 2 kids)) (named (nth 3 kids))
         (question (nth 4 kids)))
    (when (or (and decl (or (funcall none targs) (null (shanks-pn-kids targs))))
              (and (not (funcall none targs)) (cdr (shanks-pn-kids targs))))
      (shanks--perror (shanks-pn-line n) "FFI functions must specify a single return type"))
    (when (and question (eq (shanks-pn-id question) 'TK_QUESTION))
      (shanks--perror (shanks-pn-line question)
                      (if decl
                          "Partial FFI is no longer supported. 'pony_error()' has been removed, so an FFI declaration can no longer be partial. Remove the '?'."
                        "Partial FFI is no longer supported. 'pony_error()' has been removed, so an FFI call can no longer be partial. Remove the '?'.")))
    (unless (funcall none args)
      (let ((ps (shanks-pn-kids args)))
        (while ps
          (let ((p (car ps)))
            (when (and (eq (shanks-pn-id p) 'TK_PARAM)
                       (not (funcall none (nth 2 (shanks-pn-kids p)))))
              (shanks--perror (shanks-pn-line p) "FFIs parameters cannot have default values"))
            (when (and decl (eq (shanks-pn-id p) 'TK_ELLIPSIS) (cdr ps))
              (shanks--perror (shanks-pn-line p) "... must be the last parameter")))
          (setq ps (cdr ps)))))
    (unless (funcall none named)
      (shanks--perror (shanks-pn-line named) "FFIs cannot take named arguments"))))

(defun shanks--seq-or-nil (n block)
  (and n (not (eq (shanks-pn-id n) 'TK_NONE)) (shanks--seq n block)))

(defun shanks--grouped (n)
  "N, an expression that may be in parentheses."
  (let ((e (shanks--seq n nil)))
    (when (shanks-grammar-flag-p n 'AST_FLAG_IN_PARENS)
      (shanks--parenthesize e)
      (shanks--span e n))
    e))

;;; Expressions

(defun shanks--expr (n)
  "The expression or pattern N."
  (shanks--span (shanks--at-node n (shanks--expr-1 n)) n))

(defun shanks--expr-1 (n)
  (let ((id (shanks-pn-id n)))
    (cond
     ((eq id 'TK_SEQ)
      (if (shanks-grammar-flag-p n 'AST_FLAG_IN_PARENS) (shanks--grouped n) (shanks--seq n nil)))
     ((memq id shanks--infix-ops)
      (shanks--check-infix n)
      (let ((l (shanks--expr (shanks-grammar-child n 0)))
            (r (shanks--expr (shanks-grammar-child n 1))))
        (list 'binop (intern (concat (shanks--tok-text n) (if (shanks--kid n 2) "?" ""))) l r)))
     ((memq id shanks--prefix-ops)
      (shanks--prefix (shanks--tok-text n) (shanks--expr (shanks-grammar-child n 0))))
     ((memq id shanks--jumps)
      ;; As ponyc's syntax pass (syntax_return): a return or break takes
      ;; one value at most, a continue or error none; more is code that
      ;; can't be reached.
      (let* ((vs (shanks-grammar-child n 0))
             (ks (and vs (eq (shanks-pn-id vs) 'TK_SEQ)
                      (cl-remove-if (lambda (k) (eq (shanks-pn-id k) 'TK_SEMI)) (shanks-pn-kids vs))))
             (most (if (memq id '(TK_RETURN TK_BREAK)) 1 0)))
        (when (and (memq id '(TK_RETURN TK_BREAK TK_CONTINUE TK_ERROR)) (nthcdr most ks))
          (shanks--at-node (nth most ks)
            (shanks--perror (shanks-pn-line (nth most ks)) "Unreachable code"))))
      (let ((v (shanks--seq-or-nil (shanks-grammar-child n 0) nil)))
        (shanks--jump (shanks--tok-text n) v (shanks-pn-line n))))
     (t
      (pcase id
        ('TK_ASSIGN (list 'assign (shanks--expr (shanks-grammar-child n 0))
                          (shanks--expr (shanks-grammar-child n 1))))
        ('TK_AS
         ;; ponyc's syntax pass (syntax_as).
         (when (memq (shanks-pn-id (shanks-grammar-child n 0)) '(TK_INT TK_FLOAT))
           (shanks--perror (shanks-pn-line (shanks-grammar-child n 0))
                           "Cannot cast uninferred numeric literal"))
         (list 'as (shanks--expr (shanks-grammar-child n 0))
                      (shanks--type (shanks-grammar-child n 1))))
        ('TK_REFERENCE
         (when (shanks-grammar-child n 1)
           (shanks--perror (shanks-pn-line n) "a variable declaration requires 'let' or 'var'"))
         (shanks--ref (shanks--tok-text (shanks-grammar-child n 0))))
        ('TK_THIS (list 'this))
        ('TK_TRUE (list 'lit t))
        ('TK_FALSE (list 'lit nil))
        ((or 'TK_INT 'TK_FLOAT) (list 'lit (shanks-pn-value n)))
        ('TK_STRING (list 'str (shanks-pn-value n)))
        ('TK_LOCATION (list 'loc (shanks-pn-line n)))
        ('TK_TUPLE (cons 'tuple (mapcar (lambda (k) (shanks--seq k nil)) (shanks-pn-kids n))))
        ('TK_ARRAY (cons 'array (cons (and (shanks--kid n 0) (shanks--type (shanks--kid n 0)))
                                      (shanks--seq-items (shanks--seq-or-nil (shanks-grammar-child n 1) nil)))))
        ('TK_OBJECT (shanks--object n))
        ('TK_LAMBDA (shanks--lambda-node n))
        ('TK_BARELAMBDA (let ((node (shanks--lambda-node n)))
                          (puthash node t shanks-lambda-bare)
                          node))
        ('TK_FFICALL (shanks--check-ffi n nil)
                     (list 'ffi (format "%s" (shanks--tok-text (shanks-grammar-child n 0)))
                           (shanks--positional (shanks--kid n 2))
                           (shanks--ffi-return n)))
        ('TK_DOT (shanks--dot (shanks--expr (shanks-grammar-child n 0))
                              (shanks--tok-text (shanks-grammar-child n 1))))
        ('TK_TILDE (shanks--uncalled (list 'papp (shanks--expr (shanks-grammar-child n 0))
                                           (intern (shanks--tok-text (shanks-grammar-child n 1))) nil nil nil)))
        ('TK_CHAIN (shanks--uncalled (list 'chain (shanks--expr (shanks-grammar-child n 0))
                                           (intern (shanks--tok-text (shanks-grammar-child n 1))) nil nil nil)))
        ('TK_QUALIFY (shanks--qualify (shanks--expr (shanks-grammar-child n 0))
                                      (shanks--typeargs (shanks-grammar-child n 1))
                                      (shanks-pn-line n)))
        ('TK_CALL (let ((left (shanks--expr (shanks-grammar-child n 0))))
                    (shanks--call left (shanks--positional (shanks--kid n 1))
                                  (shanks--named (shanks--kid n 2))
                                  (shanks--kid n 3) (shanks-pn-line n))))
        ((or 'TK_LET 'TK_VAR 'TK_EMBED 'TK_MATCH_CAPTURE)
         (when (eq id 'TK_EMBED)
           (shanks--perror (shanks-pn-line n) "Local variables cannot be embedded"))
         (list (if (equal (shanks--tok-text n) "let") 'let 'var)
               (intern (shanks--tok-text (shanks-grammar-child n 0)))
               (and (shanks--kid n 1) (shanks--type (shanks--kid n 1)))))
        ('TK_IF (shanks--if n))
        ('TK_IFDEF (shanks--ifdef n))
        ('TK_IFTYPE_SET (shanks--iftype n))
        ('TK_MATCH
         ;; As ponyc's syntax pass (syntax_match).
         (let ((last-case (car (last (shanks--kids (shanks-grammar-child n 1))))))
           (when (and last-case (not (shanks--kid last-case 2)))
             (shanks--perror (shanks-pn-line last-case) "Last case in match must have a body")))
         (let ((m (shanks--match (shanks--seq (shanks-grammar-child n 0) nil)
                                 (mapcar #'shanks--case (shanks--kids (shanks-grammar-child n 1)))
                                 (shanks--seq-or-nil (shanks-grammar-child n 2) t)))
               (a (shanks--annotations n)))
           (when a (puthash m a shanks-node-annotations))
           m))
        ('TK_WHILE (list 'while (shanks--seq (shanks-grammar-child n 0) nil)
                         (shanks--seq (shanks-grammar-child n 1) t)
                         (shanks--seq-or-nil (shanks-grammar-child n 2) t)))
        ('TK_REPEAT (list 'repeat (shanks--seq (shanks-grammar-child n 0) t)
                          (shanks--seq (shanks-grammar-child n 1) nil)
                          (shanks--seq-or-nil (shanks-grammar-child n 2) t)))
        ('TK_FOR
         ;; (ponyc's sugar pass names the iterators first, one each where
         ;; a tuple of them is iterated together.)
         (let* ((it (shanks-grammar-child n 1))
                (ks (and it (cl-remove-if (lambda (k) (eq (shanks-pn-id k) 'TK_SEMI))
                                          (shanks-pn-kids it)))))
           (dotimes (_ (if (and ks (null (cdr ks)) (eq (shanks-pn-id (car ks)) 'TK_TUPLE))
                           (length (shanks--kids (car ks)))
                         1))
             (shanks--hygienic-name)))
         (list 'for (shanks--idseq (shanks-grammar-child n 0))
                       (shanks--seq (shanks-grammar-child n 1) nil)
                       (shanks--seq (shanks-grammar-child n 2) t)
                       (shanks--seq-or-nil (shanks-grammar-child n 3) t)))
        ('TK_WITH (list 'with
                        (mapcar (lambda (w)
                                  (let ((h (shanks--hygienic-name))
                                        (b (shanks--span (cons (shanks--idseq (shanks-grammar-child w 0))
                                                               (shanks--seq (shanks-grammar-child w 1) nil))
                                                         w)))
                                    (puthash b h shanks-node-hygienic)
                                    b))
                                (shanks-pn-kids (shanks-grammar-child n 0)))
                        (shanks--seq (shanks-grammar-child n 1) t)))
        ('TK_TRY (list 'try (shanks--seq (shanks-grammar-child n 0) t)
                       (shanks--seq-or-nil (shanks-grammar-child n 1) t)
                       (shanks--seq-or-nil (shanks-grammar-child n 2) t)))
        ('TK_RECOVER (shanks--note-cap (list 'recover (shanks--seq (shanks-grammar-child n 1) t))
                                       (shanks--cap-eph (shanks--tok-text (shanks--kid n 0)) nil)))
        ('TK_CONSUME
         ;; As ponyc's syntax pass (syntax_consume).
         (let* ((term (shanks-grammar-child n 1))
                (tid (shanks-pn-id term)))
           (unless (or (memq tid '(TK_THIS TK_REFERENCE))
                       (and (eq tid 'TK_DOT)
                            (not (memq (shanks-pn-id (shanks-grammar-child term 0)) '(TK_CALL TK_SEQ)))))
             (shanks--perror (shanks-pn-line term) "Consume expressions must specify an identifier or field")))
         (shanks--note-cap (list 'consume (shanks--expr (shanks-grammar-child n 1)))
                                       (shanks--cap-eph (shanks--tok-text (shanks--kid n 0)) nil)))
        ('TK_CONSTANT (shanks--perror (shanks-pn-line n) "Compile time expressions not yet supported"))
        (_ (shanks--perror (shanks-pn-line n) "%s isn't supported here"
                           (shanks-grammar-tk-desc id))))))))

(defun shanks--positional (n)
  "TK_POSITIONALARGS N: the arguments, or nil."
  (mapcar (lambda (k) (shanks--seq k nil)) (shanks--kids n)))

(defun shanks--named (n)
  "TK_NAMEDARGS N: ((NAME . VALUE)...), or nil."
  (mapcar (lambda (k)
            (shanks--span (cons (intern (shanks--tok-text (shanks-grammar-child k 0)))
                                (shanks--seq (shanks-grammar-child k 1) nil))
                          k))
          (shanks--kids n)))

(defun shanks--idseq (n)
  "A for or with's names: a symbol, or a list of them for a tuple."
  (if (eq (shanks-pn-id n) 'TK_TUPLE)
      (shanks--span (mapcar (lambda (k) (shanks--idseq (shanks-grammar-child k 0))) (shanks-pn-kids n))
                    n)
    (intern (shanks--tok-text (shanks-grammar-child n 0)))))

(defun shanks--if (n)
  "TK_IF N, its elseif clauses gathered: (if ((COND . BODY)...) ELSE)."
  (let ((clauses nil) (els nil) (node n))
    (while node
      (push (cons (shanks--seq (shanks-grammar-child node 0) nil)
                  (shanks--seq (shanks-grammar-child node 1) t))
            clauses)
      (let ((e (shanks--kid node 2)))
        (cond ((null e) (setq node nil))
              ((eq (shanks-pn-id e) 'TK_IF) (setq node e))
              (t (setq els (shanks--seq e t) node nil)))))
    (list 'if (nreverse clauses) els)))

(defun shanks--ifdef (n)
  "TK_IFDEF N: (ifdef COND THEN ELSE)."
  (let* ((e (shanks--kid n 2))
         (shanks--ifdef-clauses (list (shanks-grammar-child n 1) e)))
    (shanks--check-ifdef-cond (shanks-grammar-child n 0) "ifdef condition")
    (list 'ifdef (shanks--expr (shanks-grammar-child n 0))
          (shanks--seq (shanks-grammar-child n 1) t)
          (cond ((null e) nil)
                ((eq (shanks-pn-id e) 'TK_IFDEF) (shanks--span (shanks--ifdef e) e))
                (t (shanks--seq e t))))))

(defun shanks--iftype (n)
  "TK_IFTYPE_SET N: (iftype (((sub SUB SUPER) . BODY)...) ELSE)."
  (let ((clauses nil) (els nil) (node n))
    (while node
      (let ((c (shanks-grammar-child node 0)))
        (push (cons (list 'sub (shanks--type (shanks-grammar-child c 0))
                          (let ((shanks--in-constraint t))
                            (shanks--type (shanks-grammar-child c 1))))
                    (shanks--seq (shanks-grammar-child c 2) t))
              clauses))
      (let ((e (shanks--kid node 1)))
        (cond ((null e) (setq node nil))
              ((eq (shanks-pn-id e) 'TK_IFTYPE_SET) (setq node e))
              (t (setq els (shanks--seq e t) node nil)))))
    (list 'iftype (nreverse clauses) els)))

(defun shanks--case-1 (n)
  "TK_CASE N: (PATTERN GUARD BODY)."
  (shanks--span
   (list (if (shanks--kid n 0) (shanks--expr (shanks--kid n 0)) (list 'dontcare))
         (shanks--seq-or-nil (shanks-grammar-child n 1) nil)
         (shanks--seq-or-nil (shanks-grammar-child n 2) t))
   n))

(defun shanks--object-1 (n)
  "TK_OBJECT N: (object ENTITY)."
  (let* ((cap (shanks--kid n 0))
         (provides (shanks--kid n 1))
         ;; Named, as before, for the token where its members begin.
         (at (1+ (cond (provides (cdr (shanks-pn-span provides)))
                       (cap (shanks-pn-tok cap))
                       ((shanks-pn-ann n) (cdr (shanks-pn-span (shanks-pn-ann n))))
                       (t (shanks-pn-tok n)))))
         (e (make-shanks-entity :kind 'class
                                :name (intern (format "$object%d" at))
                                :file shanks--file :package shanks--package
                                :cap (and cap (intern (shanks--tok-text cap)))
                                :line (aref (aref shanks--toks at) 2)
                                :provides (and provides (shanks--provides provides)))))
    (dolist (k (shanks--kids (shanks-grammar-child n 2)))
      (when (and (memq (shanks-pn-id k) '(TK_FVAR TK_FLET TK_EMBED))
                 (not (shanks--kid k 2)))
        (shanks--perror (shanks-pn-line k) "object literal fields must be initialized")))
    (shanks--members e (shanks-grammar-child n 2))
    ;; As in ponyc, an object literal with a behaviour is an actor.
    (when (cl-some (lambda (m) (eq (shanks-method-kind m) 'be)) (shanks-entity-method-list e))
      (setf (shanks-entity-kind e) 'actor))
    (puthash (shanks-entity-name e) e shanks-object-entities)
    (list 'object e)))

(defun shanks--lambdatype-entity (n ty bare)
  "The interface the lambda type TY (from TK_LAMBDATYPE or, if BARE,
TK_BARELAMBDATYPE N) means, as ponyc's sugar pass makes it."
  (let* ((names nil)
         (walk nil))
    (setq walk (lambda (x)
                 (when (consp x)
                   (when (and (eq (car x) 'nom) (symbolp (cadr x)) (null (nth 2 x)))
                     (push (cadr x) names))
                   (mapc walk x))))
    (funcall walk (list (nth 1 ty) (nth 2 ty)))
    (let* ((tps (cl-remove-if-not (lambda (tp) (memq (car tp) names))
                                  (cl-remove-duplicates shanks--scope-tparams
                                                        :key #'car :from-end t)))
           (rcap (shanks--kid n 0))
           (e (make-shanks-entity
               :kind 'interface
               :name (intern (format "$lambda%s" (or (shanks-pn-tok n) (car-safe (shanks-pn-span n)) (cl-incf shanks--lambdatype-count))))
               :tparams tps
               :file shanks--file :package shanks--package
               :cap (if bare 'val 'ref)
               :line (shanks-pn-line n)))
           (m (make-shanks-method
               :kind 'fun :name 'apply
               :params (cl-loop for ty in (nth 1 ty) for i from 1
                                collect (list (intern (format "p%d" i)) ty nil))
               :ret (nth 2 ty)
               :partial (and (shanks--kid n 5) t)
               :entity e
               :bare bare
               :line (shanks-pn-line n)
               :cap (and rcap (not bare) (intern (shanks--tok-text rcap))))))
      (shanks--set-members e nil (list m))
      (puthash (shanks-entity-name e) e shanks-object-entities)
      e)))

(defun shanks--check-return-cap (n check what)
  "As ponyc's syntax pass: if CHECK, the return type N of WHAT (a
function or lambda) is not a capability alone."
  (when (and check n (memq (shanks-pn-id n) '(TK_ISO TK_TRN TK_REF TK_VAL TK_BOX TK_TAG)))
    (shanks--perror (shanks-pn-line n) "%s return type: %s" what (shanks--tok-text n))))

(defun shanks--lambda-node-1 (n)
  "TK_LAMBDA or TK_BAREAMBDA N."
  (shanks--check-return-cap (shanks--kid n 5) t "lambda")
  (dolist (c (shanks--kids (shanks-grammar-child n 4)))
    (when (eq (shanks-pn-id c) 'TK_THIS)
      (shanks--perror (shanks-pn-line c) "use a named capture to capture 'this'"))
    ;; As ponyc's syntax_lambda_capture.
    (when (and (eq (shanks-pn-id c) 'TK_LAMBDACAPTURE) (shanks--kid c 1) (not (shanks--kid c 2)))
      (shanks--perror (shanks-pn-line c)
                      "value missing for lambda expression capture (cannot specify type without value)")))
  (let ((tps (and (shanks--kid n 2) (shanks--typeparams (shanks--kid n 2))))
        (ps (mapcar #'shanks--lambda-param (shanks--kids (shanks-grammar-child n 3))))
        (cs (mapcar #'shanks--capture (shanks--kids (shanks-grammar-child n 4))))
        (r (and (shanks--kid n 5) (shanks--type (shanks--kid n 5)))))
    (shanks--lambda (shanks--tok-text (shanks--kid n 0)) tps ps cs r (shanks--kid n 6)
                    (shanks--seq (shanks-grammar-child n 7) t)
                    (shanks--tok-text (shanks--kid n 8)))))

(defun shanks--default-arg (n)
  "A parameter's default value: TK_SEQ around an infix expression."
  (and n (not (eq (shanks-pn-id n) 'TK_NONE))
       (shanks--expr (if (eq (shanks-pn-id n) 'TK_SEQ) (shanks-grammar-child n 0) n))))

(defun shanks--lambda-param-1 (n)
  (shanks--span (list (intern (shanks--tok-text (shanks-grammar-child n 0)))
                      (and (shanks--kid n 1) (shanks--type (shanks--kid n 1)))
                      (shanks--default-arg (shanks-grammar-child n 2)))
                n))

(defun shanks--capture (n)
  "A lambda's capture: (NAME TYPE VALUE); `this' is (this nil nil)."
  (if (eq (shanks-pn-id n) 'TK_THIS)
      (list 'this nil nil)
    (let ((c (shanks--span (list (intern (shanks--tok-text (shanks-grammar-child n 0)))
                                 (and (shanks--kid n 1) (shanks--type (shanks--kid n 1)))
                                 (and (shanks--kid n 2) (shanks--expr (shanks--kid n 2))))
                           n)))
      (puthash c (shanks-pn-line n) shanks-node-lines)
      c)))

;;; Types

(defun shanks--type (n)
  "The type N."
  (let ((ty (shanks--span (shanks--at-node n (shanks--type-1 n)) n)))
    (if (and (shanks-grammar-flag-p n 'AST_FLAG_IN_PARENS) (consp ty))
        (let ((copy (copy-sequence ty)))
          ;; The copy keeps the capability written, as (Bar box).
          (shanks--note-cap copy (gethash ty shanks-caps))
          (shanks--parenthesize copy)
          (shanks--span copy n))
      ty)))

(defun shanks--type-1 (n)
  (pcase (shanks-pn-id n)
    ('TK_NOMINAL
     (let ((cap (shanks--kid n 3)))
       (when (and cap (memq (shanks-pn-id cap) '(TK_CAP_READ TK_CAP_SEND TK_CAP_SHARE
                                                             TK_CAP_ALIAS TK_CAP_ANY))
                  (not shanks--in-constraint))
         (shanks--perror (shanks-pn-line cap)
                         "a capability set can only appear in a type constraint")))
     (let ((pkg (shanks--kid n 0)) (name (shanks--tok-text (shanks-grammar-child n 1))))
       (shanks--note-cap (list 'nom (intern (if pkg (concat (shanks--tok-text pkg) "." name) name))
                               (and (shanks--kid n 2) (shanks--typeargs (shanks--kid n 2))))
                         (shanks--cap-eph (shanks--tok-text (shanks--kid n 3))
                                          (shanks--tok-text (shanks--kid n 4))))))
    ((and (or 'TK_UNIONTYPE 'TK_ISECTTYPE) id)
     (shanks--check-infix n)
     (shanks--type-infix (if (eq id 'TK_UNIONTYPE) 'union 'isect)
                         (shanks--type (shanks-grammar-child n 0))
                         (shanks--type (shanks-grammar-child n 1))))
    ('TK_TUPLETYPE (cons 'ttuple (mapcar #'shanks--type (shanks-pn-kids n))))
    ;; As ponyc's syntax pass (syntax_thistype): an arrow converts its
    ;; own `this' sides below, so this is `this' anywhere else.
    ('TK_THISTYPE (shanks--perror (shanks-pn-line n) "in a type, 'this' can only be used as a viewpoint"))
    ((or 'TK_ISO 'TK_TRN 'TK_REF 'TK_VAL 'TK_BOX 'TK_TAG) (list 'cap (shanks--tok-text n)))
    ('TK_ARROW (cl-flet ((side (k) (if (eq (shanks-pn-id k) 'TK_THISTYPE)
                                        (shanks--span (list 'thistype) k)
                                      (shanks--type k))))
                 (list 'arrow (side (shanks-grammar-child n 0)) (side (shanks-grammar-child n 1)))))
    ((and (or 'TK_LAMBDATYPE 'TK_BARELAMBDATYPE) id)
     (shanks--hygienic-name)            ; sugar_lambdatype's
     (when (eq id 'TK_BARELAMBDATYPE)
       ;; As ponyc's syntax pass (syntax_barelambdatype).
       (cond ((shanks--kid n 0)
              (shanks--perror (shanks-pn-line n) "a bare lambda cannot specify a receiver capability"))
             ((shanks--kid n 2)
              (shanks--perror (shanks-pn-line n) "a bare lambda cannot specify type parameters"))
             ((and (shanks--kid n 6) (not (eq (shanks-pn-id (shanks--kid n 6)) 'TK_VAL)))
              (shanks--perror (shanks-pn-line n) "a bare lambda can only have a 'val' capability"))))
     (let ((cap (shanks--kid n 6)))
       (when (and cap (memq (shanks-pn-id cap) '(TK_CAP_READ TK_CAP_SEND TK_CAP_SHARE
                                                              TK_CAP_ALIAS TK_CAP_ANY))
                  (not shanks--in-constraint))
         (shanks--perror (shanks-pn-line cap)
                         "a capability set can only appear in a type constraint")))
     ;; Its type parameters are only checked, as ponyc's syntax pass does.
     (when (shanks--kid n 2) (shanks--typeparams (shanks--kid n 2)))
     (let ((ty (shanks--note-cap (list 'lambdatype (mapcar #'shanks--type (shanks--kids (shanks-grammar-child n 3)))
                                       (and (shanks--kid n 4) (shanks--type (shanks--kid n 4))))
                                 (shanks--cap-eph (shanks--tok-text (shanks--kid n 6))
                                                  (shanks--tok-text (shanks--kid n 7))))))
       (when (eq id 'TK_BARELAMBDATYPE) (puthash ty t shanks-lambda-bare))
       (unless (shanks--kid n 2)
         (puthash ty (shanks--lambdatype-entity n ty (eq id 'TK_BARELAMBDATYPE))
                  shanks-lambdatype-entities))
       ty))
    ('TK_VALUEFORMALARG
     ;; As ponyc's syntax pass: the argument, then a constant within it.
     (shanks--perror (shanks-pn-line n) "Value formal parameters not yet supported")
     (when (eq (shanks--pn-id (shanks-grammar-child n 0)) 'TK_CONSTANT)
       (shanks--perror (shanks-pn-line n) "Compile time expressions not yet supported")))
    (id (shanks--perror (shanks-pn-line n) "%s isn't a type" (shanks-grammar-tk-desc id)))))

(defun shanks--typeargs-1 (n)
  "TK_TYPEARGS N: the types."
  (let ((shanks--in-constraint nil))
    (mapcar #'shanks--type (shanks-pn-kids n))))

(defun shanks--check-constraint-ephemeral (n)
  "As ponyc's syntax pass: no ^ in the type parameter constraint N."
  (pcase (and n (shanks-pn-id n))
    ('TK_NOMINAL
     (let ((eph (shanks--kid n 4)))
       (when (and eph (eq (shanks-pn-id eph) 'TK_EPHEMERAL))
         (shanks--perror (shanks-pn-line eph)
                         "can't specify ephemeral (^) in a type parameter constraint"))))
    ((or 'TK_UNIONTYPE 'TK_ISECTTYPE 'TK_TUPLETYPE)
     (mapc #'shanks--check-constraint-ephemeral (shanks-pn-kids n)))))

(defun shanks--check-type-param-id (id)
  "As ponyc's syntax pass (check_id_type_param): the type parameter name
ID starts A-Z, and has no underscores or primes."
  (let ((s (shanks--tok-text id)) (case-fold-search nil))
    (unless (string-prefix-p "$" s)
      (let ((m (cond ((equal s "_") "type parameter name cannot be \"%s\"")
                     ((string-prefix-p "_" s) "type parameter name \"%s\" cannot start with underscores")
                     ((not (string-match-p "\\`[A-Z]" s)) "type parameter name \"%s\" must start A-Z")
                     ((string-match-p "_" s) "type parameter name \"%s\" cannot contain underscores")
                     ((string-match-p "'" s) "type parameter name \"%s\" cannot contain prime (')"))))
        (when m (shanks--perror (shanks-pn-line id) m s))))))

(defun shanks--typeparams-1 (n)
  "TK_TYPEPARAMS N: ((NAME CONSTRAINT DEFAULT)...)."
  (mapcar (lambda (k)
            (shanks--check-type-param-id (shanks-grammar-child k 0))
            (shanks--check-constraint-ephemeral (shanks--kid k 1))
            (shanks--span (list (intern (shanks--tok-text (shanks-grammar-child k 0)))
                                (and (shanks--kid k 1)
                                     (let ((shanks--in-constraint t))
                                       (shanks--type (shanks--kid k 1))))
                                (and (shanks--kid k 2) (shanks--type (shanks--kid k 2))))
                          k))
          (shanks-pn-kids n)))

(defun shanks--provides (n)
  "TK_PROVIDES N: the types provided."
  (shanks--split-provides (shanks--type (shanks-grammar-child n 0))))

;;; Definitions

(defun shanks--guard (n)
  "An iftype guard: (sub S T), or and/or of them."
  (pcase (shanks-pn-id n)
    ('TK_IFTYPEGUARD (shanks--span (list 'sub (shanks--type (shanks-grammar-child n 0))
                                         (shanks--type (shanks-grammar-child n 1)))
                                   n))
    ((and (or 'TK_IFTYPEGUARD_AND 'TK_IFTYPEGUARD_OR) id)
     ;; The whole guard's span, from its first part.
     (let* ((gs (mapcar #'shanks--guard (shanks-pn-kids n)))
            (g (shanks--span (shanks--guard-fold (if (eq id 'TK_IFTYPEGUARD_AND) 'and 'or) gs) n))
            (first (and shanks-node-spans (gethash (car gs) shanks-node-spans)))
            (span (and first (gethash g shanks-node-spans))))
       (when span (setcar span (min (car first) (car span))))
       g))))

(defun shanks--param-1 (n)
  "A method's TK_PARAM N: (NAME TYPE DEFAULT)."
  (if (eq (shanks-pn-id n) 'TK_ELLIPSIS)
      (shanks--perror (shanks-pn-line n) "... may only appear in FFI declarations")
  (shanks--span (list (intern (shanks--tok-text (shanks-grammar-child n 0)))
                      (shanks--type (shanks-grammar-child n 1))
                      (shanks--default-arg (shanks-grammar-child n 2)))
                n)))

(defun shanks--method-1 (n entity)
  "A method: TK_FUN, TK_BE or TK_NEW N, of ENTITY."
  (let* ((cap (shanks--kid n 0)) (g (shanks--kid n 5)) (doc (shanks--kid n 8))
         (shanks--method-body (shanks--kid n 7))
         (tps (and (shanks--kid n 2) (shanks--typeparams (shanks--kid n 2))))
         (shanks--scope-tparams (append tps shanks--scope-tparams)))
    (shanks--check-return-cap (shanks--kid n 4) (eq (shanks-pn-id n) 'TK_FUN) "function")
    (make-shanks-method
     :kind (intern (shanks--tok-text n)) :name (intern (shanks--tok-text (shanks-grammar-child n 1)))
     :tparams tps
     :params (delq nil (mapcar #'shanks--param (shanks--kids (shanks-grammar-child n 3))))
     :ret (and (shanks--kid n 4) (shanks--type (shanks--kid n 4)))
     :partial (and (shanks--kid n 6) t)
     :body (and (shanks--kid n 7) (shanks--seq (shanks--kid n 7) t))
     :entity entity :doc (and doc (shanks--tok-text doc))
     :guarded (and g (shanks--guard g))
     :bare (and cap (eq (shanks-pn-id cap) 'TK_AT))
     :line (shanks-pn-line n)
     :cap (and cap (not (eq (shanks-pn-id cap) 'TK_AT)) (intern (shanks--tok-text cap)))
     :annotations (shanks--annotations n))))

(defun shanks--field-1 (n)
  "A field: TK_FVAR, TK_FLET or TK_EMBED N, as (KIND NAME TYPE INIT)."
  (let ((field (list (intern (shanks--tok-text n)) (intern (shanks--tok-text (shanks-grammar-child n 0)))
                     (shanks--type (shanks-grammar-child n 1))
                     (and (shanks--kid n 2) (shanks--expr (shanks--kid n 2))))))
    (puthash field (shanks-pn-line n) shanks-field-lines)
    (shanks--span field n)))

(defun shanks--members (entity n)
  "TK_MEMBERS N, as ENTITY's fields and methods."
  (let ((fields nil) (methods nil))
    (dolist (k (shanks--kids n))
      (if (memq (shanks-pn-id k) '(TK_FVAR TK_FLET TK_EMBED))
          (push (shanks--field k) fields)
        (push (shanks--method k entity) methods)))
    (shanks--set-members entity (nreverse fields) (nreverse methods))))

(defun shanks--entity-1 (n)
  "A type's definition: TK_CLASS, TK_ACTOR, TK_TYPE and the like."
  (let* ((k (shanks--tok-text n))
         (tps (and (shanks--kid n 1) (shanks--typeparams (shanks--kid n 1))))
         (shanks--scope-tparams tps)
         (cap (shanks--kid n 2))
         (p (and (shanks--kid n 3) (shanks--type (shanks-grammar-child (shanks--kid n 3) 0))))
         (doc (shanks--kid n 6))
         (line (shanks-pn-line n)))
    (shanks--check-entity k (shanks--kid n 5) tps p
                          ;; A missing `is' clause is ponyc's TK_NONE, on
                          ;; the line of the last token read before it.
                          (let ((last (cl-loop for i in '(0 1 2 5)
                                               for c = (shanks-grammar-child n i)
                                               for x = (and (shanks-pn-p c) (shanks--node-extent c))
                                               when x maximize (cdr x))))
                            (if (and (null p) last)
                                (aref (aref shanks--toks last) 2)
                              line)))
    (when (and (equal k "type") (null p) (memq 'c_api (shanks--annotations n)))
      (shanks--perror line "exported type alias must have a target type"))
    (when (and tps (equal (shanks--tok-text (shanks-grammar-child n 0)) "Main"))
      (shanks--perror line "the Main actor cannot have type parameters"))
    (when (and p (not (equal k "type")) (memq 'nosupertype (shanks--annotations n)))
      (shanks--perror line "a 'nosupertype' type cannot specify a provides list"))
    (let ((e (make-shanks-entity
              :kind (intern k) :name (intern (shanks--tok-text (shanks-grammar-child n 0)))
              :tparams tps :annotations (shanks--annotations n)
              :file shanks--file :package shanks--package :line line
              :cap (and cap (intern (shanks--tok-text cap))))))
      (shanks--members e (shanks-grammar-child n 4))
      (if (equal k "type")
          (setf (shanks-entity-alias e) p)
        (setf (shanks-entity-provides e) (and p (shanks--split-provides p))
              (shanks-entity-doc e) (and doc (shanks--tok-text doc))))
      e)))

(defun shanks--check-infix-tree (n)
  "`shanks--check-infix' for every operator in N, which isn't converted."
  (when (memq (shanks-pn-id n) shanks--infix-ops) (shanks--check-infix n))
  (mapc #'shanks--check-infix-tree (shanks-pn-kids n)))

(defun shanks--use-1 (n)
  "TK_USE N: (PACKAGE ALIAS GUARD LINE), or nil for an FFI declaration.
GUARD is the condition after `if', as an expression, or nil."
  (let ((alias (shanks--tok-text (shanks--kid n 0)))
        (spec (shanks-grammar-child n 1)))
    (when (shanks--kid n 2)
      (shanks--check-infix-tree (shanks--kid n 2))
      (shanks--check-ifdef-cond (shanks--kid n 2) "use guard"))
    (when (eq (shanks-pn-id spec) 'TK_FFIDECL)
      (shanks--check-ffi spec t)
      (push (append (shanks--ffi-decl spec)
                    (list (and (shanks--kid n 2) (shanks--expr (shanks--kid n 2)))))
            shanks--ffi-decls))
    (when (eq (shanks-pn-id spec) 'TK_STRING)
      (when alias (push alias shanks--package-aliases))
      (list (shanks-pn-value spec) alias
            (and (shanks--kid n 2) (shanks--expr (shanks--kid n 2)))
            (shanks-pn-line n)))))

(defun shanks--ffi-return (n)
  "The return type written in the FFI declaration or call N, or nil."
  (let ((targs (nth 1 (shanks-pn-kids n))))
    (and targs (eq (shanks-pn-id targs) 'TK_TYPEARGS) (shanks-pn-kids targs)
         (shanks--type (car (shanks-pn-kids targs))))))

(defun shanks--ffi-decl-1 (n)
  "The FFI declaration N: (NAME RET PARAM-TYPES VARIADIC PACKAGE LINE)."
  (let ((params (nth 2 (shanks-pn-kids n))) (types nil) (variadic nil))
    (when (and params (eq (shanks-pn-id params) 'TK_PARAMS))
      (dolist (p (shanks-pn-kids params))
        (if (eq (shanks-pn-id p) 'TK_ELLIPSIS)
            (setq variadic t)
          (push (shanks--type (shanks-grammar-child p 1)) types))))
    (list (format "%s" (shanks--tok-text (shanks-grammar-child n 0)))
          (shanks--ffi-return n) (nreverse types) variadic shanks--package
          (shanks-pn-line n))))

(defun shanks--file (n)
  "TK_FILE N, as a module."
  (let ((uses nil) (entities nil) (shanks--ffi-decls nil) (shanks--hygienic 0))
    (dolist (k (shanks-pn-kids n))
      (pcase (shanks-pn-id k)
        ('TK_STRING nil)
        ('TK_USE (let ((u (shanks--use k))) (when u (push u uses))))
        (_ (push (shanks--entity k) entities))))
    (make-shanks-module :uses (nreverse uses) :entities (nreverse entities) :file shanks--file
                        :ffi (nreverse shanks--ffi-decls))))

;;; The node being converted, for the order of syntax errors

(defun shanks--method (n entity)
  "As `shanks--method-1', with N as the node being converted."
  (shanks--at-node n (shanks--method-1 n entity)))

(defun shanks--entity (n)
  "As `shanks--entity-1', with N as the node being converted."
  (shanks--at-node n (shanks--entity-1 n)))

(defun shanks--field (n)
  "As `shanks--field-1', with N as the node being converted."
  (shanks--at-node n (shanks--field-1 n)))

(defun shanks--param (n)
  "As `shanks--param-1', with N as the node being converted."
  (shanks--at-node n (shanks--param-1 n)))

(defun shanks--object (n)
  "As `shanks--object-1', with N as the node being converted."
  (shanks--at-node n (shanks--object-1 n)))

(defun shanks--lambda-node (n)
  "As `shanks--lambda-node-1', with N as the node being converted."
  (shanks--at-node n (shanks--lambda-node-1 n)))

(defun shanks--lambda-param (n)
  "As `shanks--lambda-param-1', with N as the node being converted."
  (shanks--at-node n (shanks--lambda-param-1 n)))

(defun shanks--typeparams (n)
  "As `shanks--typeparams-1', with N as the node being converted."
  (shanks--at-node n (shanks--typeparams-1 n)))

(defun shanks--case (n)
  "As `shanks--case-1', with N as the node being converted."
  (shanks--at-node n (shanks--case-1 n)))

(defun shanks--seq (n block)
  "As `shanks--seq-1', with N as the node being converted."
  (shanks--at-node n (shanks--seq-1 n block)))

(defun shanks--typeargs (n)
  "As `shanks--typeargs-1', with N as the node being converted."
  (shanks--at-node n (shanks--typeargs-1 n)))

(defun shanks--use (n)
  "As `shanks--use-1', with N as the node being converted."
  (shanks--at-node n (shanks--use-1 n)))

(defun shanks--ffi-decl (n)
  "As `shanks--ffi-decl-1', with N as the node being converted."
  (shanks--at-node n (shanks--ffi-decl-1 n)))

;;; Entry points

(defun shanks-parse-tokens (tokens &optional file)
  "Parse TOKENS (from `shanks-lex-buffer') into a `shanks-module'."
  (let* ((shanks--toks tokens)
         (shanks--file file)
         (shanks--package-aliases nil)
         (parsed (shanks-grammar-parse tokens)))
    (when (cdr parsed)
      ;; ponyc's syntax errors, the first as the error and all of them after.
      (let ((err (car (cdr parsed))))
        (signal 'shanks-syntax-error
                (list (format "%s:%d: syntax error: %s" (or file "<input>") (car err) (cadr err))
                      (car err) (cadr err) (cdr parsed)))))
    ;; The syntax pass's errors are gathered, and signalled together.
    (let* ((shanks--soft-errors (list 'soft))
           (shanks--deferred-errors nil)
           (module (condition-case err
                       (progn (shanks--check-annotations (car parsed))
                              (shanks--file (car parsed)))
                     ;; Converting what an error was noted in can fail.
                     (error (if (cdr shanks--soft-errors) nil (signal (car err) (cdr err))))))
           (errs (reverse (cdr shanks--soft-errors))))
      (when errs
        ;; In the order ponyc's syntax pass finds them: a node's before
        ;; those within it, and those of a node before those after it.
        (setq errs (mapcar #'cdr (cl-stable-sort
                                  (cl-loop for e in errs for i from 0 collect (cons i e))
                                  #'shanks--perror-before-p)))
        ;; The module too, as far as it was converted, for the syntax
        ;; pass's other checks, which the checker makes.
        (signal 'shanks-syntax-error
                (list (format "%s:%d: %s" (or file "<input>") (car (car errs)) (cadr (car errs)))
                      (car (car errs)) (cadr (car errs))
                      (mapcar (lambda (e) (list (car e) (cadr e))) errs)
                      module)))
      (when shanks--deferred-errors
        (puthash module (reverse shanks--deferred-errors) shanks-module-syntax-errors))
      module)))

(defun shanks--check-annotations (n &optional parent)
  "As ponyc's syntax pass (syntax_annotation), the annotations in the
tree N, whose parent is PARENT: none starts with ponyint, and only
inline takes an argument, a positive one that fits in 64 bits.  Where
each may appear is the rules' to check on definitions and methods;
here, elsewhere, likely and unlikely only on an if, a while, a case or
a repeat's until (check_annotation_location), and exhaustive only on
a match."
  (let ((a (shanks-pn-ann n))
        (definition (memq (shanks-pn-id n)
                          '(TK_CLASS TK_ACTOR TK_PRIMITIVE TK_STRUCT TK_TRAIT
                            TK_INTERFACE TK_TYPE TK_FUN TK_BE TK_NEW))))
    (when a
      (dolist (elem (shanks-pn-kids a))
        (let* ((name (shanks--tok-text elem))
               (arg (car (shanks-pn-kids elem)))
               (value (and arg (eq (shanks-pn-id arg) 'TK_INT) (shanks-pn-value arg))))
          (cond
           ((and (not definition) (member name '("likely" "unlikely"))
                 (not (memq (shanks-pn-id n) '(TK_IF TK_WHILE TK_CASE)))
                 (not (and parent (eq (shanks-pn-id parent) 'TK_REPEAT)
                           (eq (nth 1 (shanks-pn-kids parent)) n))))
            (push (list (shanks-pn-line elem)
                        (format "a '%s' annotation can only appear on the condition of an if, while, or until, or on the case of a match"
                                name))
                  shanks--deferred-errors))
           ((and (not definition) (equal name "exhaustive")
                 (not (eq (shanks-pn-id n) 'TK_MATCH)))
            (push (list (shanks-pn-line elem)
                        "an 'exhaustive' annotation can only appear on a match expression")
                  shanks--deferred-errors))
           ((string-prefix-p "ponyint" name)
            (shanks--perror (shanks-pn-line elem)
                            "annotations starting with 'ponyint' are reserved for internal use"))
           ((and value (not (equal name "inline")))
            (shanks--perror (shanks-pn-line elem)
                            "annotation '%s' does not accept an argument" name))
           ((and value (= value 0))
            (shanks--perror (shanks-pn-line elem) "'inline' argument must be a positive integer"))
           ((and value (> value 18446744073709551615))
            (shanks--perror (shanks-pn-line elem) "'inline' argument is too large")))))))
  (dolist (k (shanks-pn-kids n))
    (when k (shanks--check-annotations k n))))

(defun shanks-parse-file (path)
  "Parse the Pony source file at PATH."
  (shanks-parse-tokens (shanks-lex-file path) path))

(defun shanks-parse-string (source &optional name)
  "Parse the Pony SOURCE string."
  (shanks-parse-tokens (shanks-lex-string source) name))

(provide 'shanks-parser)

;;; shanks-parser.el ends here
