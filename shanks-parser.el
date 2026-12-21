;;; shanks-parser.el --- Parser for the Pony programming language  -*- lexical-binding: t -*-

;;; Commentary:

;; Pony's grammar, and the parser made from it.  The grammar is
;; ponyc's (src/libponyc/ast/parser.c), rule for rule and by the same
;; names, written in the s-expression EBNF of shanks-grammar.el, which
;; compiles it into a recursive-descent parser.  Each rule's action
;; builds Shanks's own trees, described below, from what it matched.
;; It takes the tokens of shanks-lexer.el and returns a `shanks-module'.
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
;;   (object ENTITY) (ffi NAME ARGS)
;;
;; Types are lists too:
;;
;;   (nom NAME ARGS)  (union T...)  (isect T...)  (ttuple T...)
;;   (arrow LEFT RIGHT)  (thistype)  (cap NAME)  (lambdatype PARAMS RET)
;;
;; Pony gives all infix operators, `as' included, the same precedence,
;; reading them left to right, and rejects an expression that mixes two
;; different binary operators without parentheses.  The parser does
;; the same, so `x + y as U8' is (x + y) as U8, as ponyc reads it.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'shanks-lexer)
(require 'shanks-grammar)

(cl-defstruct shanks-module
  uses entities file)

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

;;; Token stream

(defvar shanks--toks nil "Token vector being parsed.")
(defvar shanks--pos 0 "Index of the current token.")
(defvar shanks--file nil "Name of the file being parsed.")
(defvar shanks--package-aliases nil "Package aliases from `use' clauses.")
(defvar shanks--package nil "Name of the package being parsed.")

(defvar shanks-node-lines (make-hash-table :test 'eq :weakness 'key)
  "Source lines of call nodes, for error messages and __loc defaults.")

(defvar shanks-intrinsics (make-hash-table :test 'eq :weakness 'key)
  "Nodes that stand for compile_intrinsic or compile_error: the interpreter
treats them as errors, the checker leaves them alone.")

(defvar shanks-lambda-tparams (make-hash-table :test 'eq :weakness 'key)
  "Type parameters of lambdas that have them.")

(defvar shanks-lambda-bare (make-hash-table :test 'eq :weakness 'key)
  "The lambda nodes written as bare lambdas, @{...}.")

(defvar shanks-partial-marks (make-hash-table :test 'eq :weakness 'key)
  "Calls and other expressions written with a `?' after them.")

(defvar shanks-field-lines (make-hash-table :test 'eq :weakness 'key)
  "Source lines of field declarations, (KIND NAME TYPE INIT) lists.")

(defvar shanks-statement-lines (make-hash-table :test 'eq :weakness 'key)
  "Source lines of the expressions that make up sequences: the places
where the debugger can stop.")

(defsubst shanks--tok (&optional ahead)
  (aref shanks--toks (min (+ shanks--pos (or ahead 0))
                          (1- (length shanks--toks)))))
(defsubst shanks--peek (&optional ahead) (aref (shanks--tok ahead) 0))
(defsubst shanks--peek-value (&optional ahead) (aref (shanks--tok ahead) 1))
(defsubst shanks--peek-nl () (aref (shanks--tok) 3))
(defsubst shanks--line () (aref (shanks--tok) 2))

(defun shanks--next ()
  (prog1 (shanks--tok) (cl-incf shanks--pos)))

(defsubst shanks--position () shanks--pos)

(defvar shanks-node-spans nil
  "When a hash table, the parser records in it the buffer positions of
each node it makes, as (START . END).  The editing support uses this to
find the expression at point.")

(defvar shanks--parenthesized)          ; below, with the tree helpers

(defun shanks--note-span (value start)
  "Note that VALUE, a rule's value, came from the tokens from index START
up to the current token, and return VALUE."
  (when (and shanks-node-spans (consp value) (symbolp (car value))
             (> shanks--pos start)
             ;; A node keeps its innermost span, except that (E) widens
             ;; E's to take in the parentheses.
             (or (not (gethash value shanks-node-spans))
                 (gethash value shanks--parenthesized)))
    (let ((beg (aref (aref shanks--toks start) 4))
          (end (aref (aref shanks--toks (1- shanks--pos)) 5)))
      ;; A node can begin before its rule did: in a.b or a + b, the rule
      ;; for `.b' or `+ b' made the node, whose first part came earlier.
      (let ((kids (cdr value)))
        (while (consp kids)
          (let ((s (and (consp (car kids)) (gethash (car kids) shanks-node-spans))))
            (when (and s (< (car s) beg)) (setq beg (car s))))
          (setq kids (cdr kids))))
      (puthash value (cons beg end) shanks-node-spans)))
  value)

(defun shanks--perror (fmt &rest args)
  (let ((tok (shanks--tok)))
    (signal 'shanks-syntax-error
            (list (format "%s:%d: %s (at %s)"
                          (or shanks--file "<input>") (aref tok 2)
                          (apply #'format fmt args)
                          (if (eq (aref tok 0) :eof) "end of file"
                            (format "`%s'" (aref tok 1))))
                  (aref tok 2)
                  (format "%s (at %s)" (apply #'format fmt args)
                          (if (eq (aref tok 0) :eof) "end of file"
                            (format "`%s'" (aref tok 1))))))))

(defun shanks--accept (type)
  (when (eq (shanks--peek) type)
    (shanks--next)))

(defun shanks--expect (type &optional what)
  (if (eq (shanks--peek) type)
      (shanks--next)
    (shanks--perror "expected %s" (or what (format "`%s'" type)))))

(defun shanks--expect-id ()
  (aref (shanks--expect :id "an identifier") 1))

(defun shanks--type-name-p (name)
  "Non-nil if NAME (a string) is spelt like a type: Foo or _Foo."
  (let ((case-fold-search nil))
    (string-match-p "\\`_?[A-Z]" name)))

(defvar shanks-caps (make-hash-table :test 'eq :weakness 'key)
  "Reference capabilities written in the source, which the interpreter
ignores but the checker needs: map from a node (a type, or a recover,
consume, lambda or object expression) to (CAP . EPH).  CAP is a symbol
such as `iso' or `#read', or nil; EPH is `^', `!' or nil.  For a lambda
it is (RECEIVER-CAP OBJECT-CAP . PARTIAL).")

(defun shanks--note-cap (node cap)
  "Record CAP for NODE, and return NODE."
  (when cap (puthash node cap shanks-caps))
  node)


;;; Building trees
;;
;; Helpers for the grammar's actions.

(defvar shanks--parenthesized (make-hash-table :test 'eq :weakness 'key)
  "Expressions and types written in parentheses, which may mix operators.")

(defvar shanks--uncalled (make-hash-table :test 'eq :weakness 'key)
  "Chains (a.>f) and partial applications (a~f) not yet given arguments.")

(defun shanks--cap-eph (cap eph)
  "(CAP . EPH) as `shanks-caps' records them, from token texts, or nil."
  (and (or cap eph) (cons (and cap (intern cap)) (and eph (intern eph)))))

(defun shanks--split-provides (type)
  (if (eq (car type) 'isect) (cdr type) (list type)))

(defun shanks--operator-family (op)
  "OP, less the ? of a partial operator: a +? b + c doesn't mix operators."
  (let ((name (symbol-name op)))
    (if (and (string-suffix-p "?" name) (> (length name) 1))
        (intern (substring name 0 -1))
      op)))

(defun shanks--check-mixing (left kind op)
  "Signal ponyc's error if LEFT, an unparenthesised infix expression or
type of KIND (binop, union, isect), has an operator other than OP."
  (when (and (memq (car-safe left) '(binop union isect))
             (not (gethash left shanks--parenthesized))
             (if (eq kind 'binop)
                 (or (not (eq (car left) 'binop))
                     (not (eq (shanks--operator-family (cadr left))
                              (shanks--operator-family op))))
               (not (eq (car left) kind))))
    (shanks--perror "Operator precedence is not supported. Parentheses required.")))

(defun shanks--binop (left op partial right)
  (let ((op (intern (concat op (if partial "?" "")))))
    (list 'binop op left right)))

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

(defun shanks--qualify (left targs)
  "LEFT[TARGS]: type arguments for a method, or a type."
  (shanks-case left
    ((dot e name nil) (list 'dot e name targs))
    (((chain papp) e name nil . _) :if (gethash left shanks--uncalled)
     (shanks--uncalled (list (car left) e name targs nil nil)))
    ((ref name) (list 'dot (list 'this) name targs))
    ((typeref (nom name nil)) (list 'typeref (list 'nom name targs)))
    (((return break continue error) . _)
     (shanks--perror "a receiver can't be an expression that jumps away with no value"))
    (_ (shanks--perror "type arguments here are not supported"))))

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

(defun shanks--jump (kind value)
  (shanks-case kind
    ("return" (list 'return value))
    ("break" (list 'break value))
    ("continue" (list 'continue))
    ("error" (list 'error))
    ("compile_intrinsic"
     (when value (shanks--perror "a compile intrinsic must be the entire body"))
     (let ((node (list 'error))) (puthash node 'intrinsic shanks-intrinsics) node))
    ("compile_error" (let ((node (list 'error))) (puthash node 'compile-error shanks-intrinsics) node))))

(defun shanks--check-entity (kind api tparams type)
  "ponyc's syntax-pass checks on an entity's head, with its messages.
KIND is the keyword, API the `@' of a C API, TPARAMS and TYPE the
type parameters and the `is' clause."
  (cond
   ((and (equal kind "type") (null type))
    (shanks--perror "a type alias must specify a type"))
   ((and api (not (equal kind "actor")))
    (shanks--perror (format "%s cannot specify C api"
                            (if (equal kind "type") "type alias" kind))))
   ((and api tparams)
    (shanks--perror "generic actor cannot specify C api"))))

(defun shanks--jump-p (e)
  "Whether E is a jump: return, break, continue or error.
In parentheses it is an ordinary expression, as in ponyc, so code may follow it."
  (and (memq (car-safe e) '(return break continue error))
       (not (gethash e shanks--parenthesized))))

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

(defun shanks--field (kind name type init line)
  (let ((field (list (intern kind) (intern name) type init)))
    (puthash field line shanks-field-lines)
    field))

(defun shanks--use (alias package)
  (when package
    (when alias (push alias shanks--package-aliases))
    (list package alias)))

;;; Pony's grammar
;;
;; ponyc's rules, from src/libponyc/ast/parser.c, by the same names and
;; in the same order, with :inline where ponyc has PRINT_INLINE().  So
;; `shanks-grammar-antlr' prints exactly the parser rules of ponyc's
;; pony.g (`ponyc --antlr'), which tests/lisp/shanks-grammar-tests.el
;; checks.  Keep it so: change a rule here as ponyc changes it there.
;;
;; Where ponyc has a rule twice, for an expression that starts a line
;; (next...) or a match case (case...), so does this grammar: they
;; differ only in their first tokens.  ponyc's test-only rules ($noseq
;; and the like) are left out; its printer leaves them out too.  The
;; actions after => build Shanks's trees, and some give the errors of
;; ponyc's syntax pass (`shanks--check-entity').

(defun shanks--tok-value (tok) (aref tok 1))
(defun shanks--id-p (type) (eq type :id))
(defun shanks--int-p (type) (eq type :int))
(defun shanks--float-p (type) (eq type :float))
(defun shanks--string-p (type) (eq type :string))
(defun shanks--eof-p (type) (eq type :eof))
(defun shanks--lparen-new-p (type) (eq type 'LPAREN_NEW))
(defun shanks--lsquare-new-p (type) (eq type 'LSQUARE_NEW))
(defun shanks--minus-new-p (type) (eq type 'MINUS_NEW))
(defun shanks--minus-tilde-new-p (type) (eq type 'MINUS_TILDE_NEW))

(shanks-defgrammar shanks-pony
    (:prefix "shanks--g-"
     :peek shanks--peek :next shanks--next :value shanks--tok-value :error shanks--perror
     :span shanks--note-span :position shanks--position
     :classes ((ID . shanks--id-p) (INT . shanks--int-p) (FLOAT . shanks--float-p)
               (STRING . shanks--string-p) (EOF . shanks--eof-p)
               (LPAREN_NEW . shanks--lparen-new-p) (LSQUARE_NEW . shanks--lsquare-new-p)
               (MINUS_NEW . shanks--minus-new-p) (MINUS_TILDE_NEW . shanks--minus-tilde-new-p))
     :class-names ((ID . "an identifier") (INT . "a number") (FLOAT . "a number")
                   (STRING . "a string")
                   (EOF . "a type, interface, trait, primitive, class, actor, member or method")
                   (LPAREN_NEW . "`('") (LSQUARE_NEW . "`['")
                   (MINUS_NEW . "`-'") (MINUS_TILDE_NEW . "`-~'")))

  ;;; Types

  (provides "a provided type" :inline
    type@ty => (shanks--split-provides ty))

  (defaultarg "a default value" :inline
    infix@e => e)

  (param "a parameter"
    ID@n ":" type@ty ["=" defaultarg@d]
    => (list (intern n) ty d))

  (ellipsis "`...'"
    "..." => nil)

  ;; As ponyc's syntax pass: only an FFI declaration may end with `...'.
  (method_ellipsis "`...'"
    "..." (do (shanks--perror "... may only appear in FFI declarations")))

  (literal "a literal"
    "true"@tr | "false"@fa | INT@n | FLOAT@n | STRING@s
    => (cond (tr (list 'lit t)) (fa (list 'lit nil)) (s (list 'str s)) (t (list 'lit n))))

  (const_expr "a compile-time expression" :inline
    "#" (do (shanks--perror "compile-time expressions (#) are not supported")) postfix)

  (typeargliteral "a type argument" :inline
    literal (do (shanks--perror "value type arguments are not supported")))

  (typeargconst "a type argument" :inline
    const_expr)

  (typearg "a type argument"
    type@ty | typeargliteral | typeargconst => ty)

  (typeparam "a type parameter"
    ID@n [":" type@c] ["=" typearg@d]
    => (list (intern n) c d))

  (params "parameters"
    (param@+ps | method_ellipsis) (* "," (param@+ps | method_ellipsis))
    => ps)

  (typeparams "type parameters"
    ("[" | LSQUARE_NEW) typeparam@+ps (* "," typeparam@+ps) "]"
    => ps)

  (typeargs "type arguments"
    "[" typearg@+as (* "," typearg@+as) "]"
    => as)

  (cap "a capability"
    ("iso" | "trn" | "ref" | "val" | "box" | "tag")@c => c)

  (gencap "a generic capability"
    ("#read" | "#send" | "#share" | "#alias" | "#any")@c => c)

  (bare "`@'"
    "@" => t)

  (nominal "a type"
    ID@n ["." ID@m] [typeargs@as] [(cap | gencap)@c] [("^" | "!")@e]
    => (shanks--note-cap (list 'nom (intern (if m (concat n "." m) n)) as)
                         (shanks--cap-eph c e)))

  ((uniontype left) "a type"
    "|" (do (shanks--check-mixing left 'union nil)) type@r
    => (shanks--type-infix 'union left r))

  ((isecttype left) "a type"
    "&" (do (shanks--check-mixing left 'isect nil)) type@r
    => (shanks--type-infix 'isect left r))

  (infixtype "a type"
    type@ty (* (uniontype ty)@ty | (isecttype ty)@ty)
    => ty)

  ((tupletype first) "a tuple type"
    "," infixtype@+ts (* "," infixtype@+ts)
    => (cons 'ttuple (cons first ts)))

  (groupedtype "a type" :inline
    ("(" | LPAREN_NEW) infixtype@ty [(tupletype ty)@ty] ")"
    => (shanks--parenthesize (if (consp ty) (copy-sequence ty) ty)))

  (thistype "`this'" :inline
    "this" => (list 'thistype))

  (typelist "parameter types" :inline
    type@+ts (* "," type@+ts) => ts)

  (lambdatype "a lambda type"
    "{" [cap] [ID] [typeparams] ("(" | LPAREN_NEW) [typelist@ps] ")"
    [":" type@r] ["?"] "}" [(cap | gencap)@c] [("^" | "!")@e]
    => (shanks--note-cap (list 'lambdatype ps r) (shanks--cap-eph c e)))

  (barelambdatype "a bare lambda type"
    "@{" [cap] [ID] [typeparams] ("(" | LPAREN_NEW) [typelist@ps] ")"
    [":" type@r] ["?"] "}" [(cap | gencap)@c] [("^" | "!")@e]
    => (shanks--note-cap (list 'lambdatype ps r) (shanks--cap-eph c e)))

  (atomtype "a type"
    thistype@ty | cap@c | groupedtype@ty | nominal@ty | lambdatype@ty | barelambdatype@ty
    => (if c (list 'cap c) ty))

  ((viewpoint left) "a viewpoint" :inline
    "->" type@r => (list 'arrow left r))

  (type "a type"
    atomtype@ty [(viewpoint ty)@ty] => ty)

  ;;; Arguments

  (namedarg "a named argument"
    ID@n "=" (rawseq nil)@v => (cons (intern n) v))

  (named "named arguments"
    "where" namedarg@+ns (* "," namedarg@+ns) => ns)

  (positional "arguments"
    (rawseq nil)@+as (* "," (rawseq nil)@+as) => as)

  ;;; Annotations: \nodoc\, \likely\ and so on, which Shanks ignores but
  ;;; for a type's \nosupertype\

  (annotationint "an annotation argument" :inline
    INT)

  (annotationids "annotation arguments" :inline
    ID (* "," ID))

  (annotationelem "an annotation"
    ID@n ["(" (annotationint | annotationids) ")"] => (intern n))

  (annotations "annotations" :inline
    "\\" annotationelem@+as (* "," annotationelem@+as) "\\" => as)

  ;;; Lambdas, objects, arrays, tuples

  (object "an object literal" :inline
    "object" [annotations] [cap@c] ["is" provides@p]
    (do (setq e (make-shanks-entity :kind 'class
                                    :name (intern (format "$object%d" shanks--pos))
                                    :file shanks--file :package shanks--package
                                    :cap (and c (intern c)) :line (shanks--line)
                                    :provides p)))
    (members e) "end"
    ;; As in ponyc, an object literal with a behaviour is an actor.
    => (progn
         (when (cl-some (lambda (m) (eq (shanks-method-kind m) 'be)) (shanks-entity-method-list e))
           (setf (shanks-entity-kind e) 'actor))
         (list 'object e)))

  (lambdaparam "a parameter"
    ID@n [":" type@ty] ["=" defaultarg@d] => (list (intern n) ty d))

  (lambdaparams "parameters"
    lambdaparam@+ps (* "," lambdaparam@+ps) => ps)

  (lambdacapture "a capture"
    ID@n [":" type@ty] ["=" infix@d] => (list (intern n) ty d))

  ;; A capture of `this' is kept as (this nil nil), like a named one.
  (lambdacaptures "captures"
    ("(" | LPAREN_NEW) (lambdacapture@+cs | thisliteral@+cs)
    (* "," (lambdacapture@+cs | thisliteral@+cs)) ")"
    => (mapcar (lambda (c) (if (equal c '(this)) (list 'this nil nil) c)) cs))

  (lambda "a lambda" :inline
    "{" [annotations] [cap@rc] [ID] [typeparams@tps] ("(" | LPAREN_NEW) [lambdaparams@ps] ")"
    [lambdacaptures@cs] [":" type@r] ["?"@p] "=>" (rawseq t)@b "}" [cap@oc]
    => (shanks--lambda rc tps ps cs r p b oc))

  (barelambda "a bare lambda" :inline
    "@{" [annotations] [cap@rc] [ID] [typeparams@tps] ("(" | LPAREN_NEW) [lambdaparams@ps] ")"
    [lambdacaptures@cs] [":" type@r] ["?"@p] "=>" (rawseq t)@b "}" [cap@oc]
    => (let ((node (shanks--lambda rc tps ps cs r p b oc)))
         (puthash node t shanks-lambda-bare)
         node))

  (arraytype "an array element type" :inline
    "as" type@ty ":" => ty)

  (array "an array literal" :inline
    ("[" | LSQUARE_NEW) [arraytype@ty] [(rawseq nil)@es] "]"
    => (cons 'array (cons ty (shanks--seq-items es))))

  (nextarray "an array literal" :inline
    LSQUARE_NEW [arraytype@ty] [(rawseq nil)@es] "]"
    => (cons 'array (cons ty (shanks--seq-items es))))

  ((tuple first) "a tuple"
    "," (rawseq nil)@+es (* "," (rawseq nil)@+es)
    => (cons 'tuple (cons first es)))

  (groupedexpr "an expression" :inline
    ("(" | LPAREN_NEW) (rawseq nil)@e [(tuple e)@tu] ")"
    => (or tu (shanks--parenthesize e)))

  (nextgroupedexpr "an expression" :inline
    LPAREN_NEW (rawseq nil)@e [(tuple e)@tu] ")"
    => (or tu (shanks--parenthesize e)))

  ;;; Atoms and postfix expressions

  (thisliteral "`this'"
    "this" => (list 'this))

  ;; ponyc takes `x: T' here, to say later that a local needs `let' or `var'.
  (ref "a name" :inline
    ID@n [":" (do (shanks--perror "a local variable needs `let' or `var'")) type]
    => (shanks--ref n))

  (location "`__loc'" :inline
    (do (setq l (shanks--line))) "__loc" => (list 'loc l))

  (ffi "an FFI call" :inline
    "@" (ID@n | STRING@n) [typeargs] ("(" | LPAREN_NEW) [positional@as] [named] ")" ["?"]
    => (list 'ffi n as))

  (atom "an expression"
    ref@e | thisliteral@e | literal@e | groupedexpr@e | array@e | object@e | lambda@e
    | barelambda@e | ffi@e | location@e | cond@e | whileloop@e | forloop@e
    => e)

  (caseatom "a pattern"
    ref@e | thisliteral@e | literal@e | groupedexpr@e | array@e | object@e | lambda@e
    | barelambda@e | ffi@e | location@e | whileloop@e | forloop@e
    => e)

  (nextatom "an expression"
    ref@e | thisliteral@e | literal@e | nextgroupedexpr@e | nextarray@e | object@e | lambda@e
    | barelambda@e | ffi@e | location@e | cond@e | whileloop@e | forloop@e
    => e)

  ((dot left) "a member"
    "." ID@n => (shanks--dot left n))

  ((tilde left) "a partial application"
    "~" ID@n => (shanks--uncalled (list 'papp left (intern n) nil nil nil)))

  ((chain left) "a method chain"
    ".>" ID@n => (shanks--uncalled (list 'chain left (intern n) nil nil nil)))

  ((qualify left) "type arguments"
    typeargs@as => (shanks--qualify left as))

  ((call left) "arguments"
    (do (setq l (shanks--line))) "(" [positional@as] [named@ns] ")" ["?"@p]
    => (shanks--call left as ns p l))

  (postfix "an expression"
    atom@e (* (dot e)@e | (tilde e)@e | (chain e)@e | (qualify e)@e | (call e)@e)
    => e)

  (casepostfix "a pattern"
    caseatom@e (* (dot e)@e | (tilde e)@e | (chain e)@e | (qualify e)@e | (call e)@e)
    => e)

  (nextpostfix "an expression"
    nextatom@e (* (dot e)@e | (tilde e)@e | (chain e)@e | (qualify e)@e | (call e)@e)
    => e)

  ;;; Patterns and prefix expressions

  (local "a local variable" :inline
    ("var" | "let" | "embed")@k ID@n [":" type@ty]
    => (list (if (equal k "let") 'let 'var) (intern n) ty))

  (prefix "an expression" :inline
    ("not" | "addressof" | "-" | "-~" | MINUS_NEW | MINUS_TILDE_NEW | "digestof")@op parampattern@e
    => (shanks--prefix op e))

  (caseprefix "a pattern" :inline
    ("not" | "addressof" | "-" | "-~" | MINUS_NEW | MINUS_TILDE_NEW | "digestof")@op caseparampattern@e
    => (shanks--prefix op e))

  (nextprefix "an expression" :inline
    ("not" | "addressof" | MINUS_NEW | MINUS_TILDE_NEW | "digestof")@op parampattern@e
    => (shanks--prefix op e))

  (parampattern "an expression"
    prefix@e | postfix@e => e)

  (caseparampattern "a pattern"
    caseprefix@e | casepostfix@e => e)

  (nextparampattern "an expression"
    nextprefix@e | nextpostfix@e => e)

  (pattern "an expression"
    local@e | parampattern@e => e)

  (casepattern "a pattern"
    local@e | caseparampattern@e => e)

  (nextpattern "an expression"
    local@e | nextparampattern@e => e)

  (idseqmulti "names" :inline
    ("(" | LPAREN_NEW) idseq_in_seq@+ns (* "," idseq_in_seq@+ns) ")" => ns)

  (idseqsingle "a name" :inline
    ID@n => (intern n))

  (idseq_in_seq "a name"
    idseqsingle@n | idseqmulti@n => n)

  (idseq "a name"
    idseqsingle@n | idseqmulti@n => n)

  ;;; Control expressions

  (elseclause "an else clause" :inline
    "else" annotatedseq@e => e)

  (elseif "an elseif clause"
    "elseif" [annotations] (rawseq nil)@c "then" seq@b [elseif@more | elseclause@els]
    => (cons (cons (cons c b) (car more)) (if more (cdr more) els)))

  (cond "an if expression" :inline
    "if" [annotations] (rawseq nil)@c "then" seq@b [elseif@more | elseclause@els] "end"
    => (list 'if (cons (cons c b) (car more)) (if more (cdr more) els)))

  (elseifdef "an elseif clause"
    "elseif" [annotations] infix@c "then" seq@b [elseifdef@e | elseclause@e]
    => (list 'ifdef c b e))

  (ifdef "an ifdef expression" :inline
    "ifdef" [annotations] infix@c "then" seq@b [elseifdef@e | elseclause@e] "end"
    => (list 'ifdef c b e))

  (iftype "an iftype clause"
    type@s "<:" type@ty "then" seq@b => (cons (list 'sub s ty) b))

  (elseiftype "an elseif clause"
    "elseif" [annotations] iftype@c [elseiftype@more | elseclause@els]
    => (cons (cons c (car more)) (if more (cdr more) els)))

  (iftypeset "an iftype expression" :inline
    "iftype" [annotations] iftype@c [elseiftype@more | elseclause@els] "end"
    => (list 'iftype (cons c (car more)) (if more (cdr more) els)))

  (caseexpr "a case"
    "|" [annotations] [casepattern@p] ["if" (rawseq nil)@g] ["=>" (rawseq t)@b]
    => (list (or p (list 'dontcare)) g b))

  (cases "cases" :inline
    (* caseexpr@+cs) => cs)

  (match "a match expression" :inline
    "match" [annotations] (rawseq nil)@s cases@cs ["else" annotatedseq@e] "end"
    => (shanks--match s cs e))

  (whileloop "a while loop" :inline
    "while" [annotations] (rawseq nil)@c "do" seq@b ["else" annotatedseq@e] "end"
    => (list 'while c b e))

  (repeat "a repeat loop" :inline
    "repeat" [annotations] seq@b "until" (annotatedrawseq nil)@c
    ["else" annotatedseq@e] "end"
    => (list 'repeat b c e))

  (forloop "a for loop" :inline
    "for" [annotations] idseq@p "in" (rawseq nil)@i "do" (rawseq t)@b
    ["else" annotatedseq@e] "end"
    => (list 'for p i b e))

  (withelem "a with binding"
    idseq@n "=" (rawseq nil)@v => (cons n v))

  (withexpr "with bindings" :inline
    withelem@+ws (* "," withelem@+ws) => ws)

  (with "a with expression" :inline
    "with" [annotations] withexpr@ws "do" (rawseq t)@b "end" => (list 'with ws b))

  (try_block "a try expression" :inline
    "try" [annotations] seq@b ["else" annotatedseq@e] ["then" annotatedseq@th] "end"
    => (list 'try b e th))

  (recover "a recover expression" :inline
    "recover" [annotations] [cap@c] seq@b "end"
    => (shanks--note-cap (list 'recover b) (shanks--cap-eph c nil)))

  (consume "a consume expression" :inline
    "consume" [cap@c] term@e
    => (shanks--note-cap (list 'consume e) (shanks--cap-eph c nil)))

  (term "an expression"
    cond@e | ifdef@e | iftypeset@e | match@e | whileloop@e | repeat@e | forloop@e | with@e
    | try_block@e | recover@e | consume@e | pattern@e | const_expr
    => e)

  (nextterm "an expression"
    cond@e | ifdef@e | iftypeset@e | match@e | whileloop@e | repeat@e | forloop@e | with@e
    | try_block@e | recover@e | consume@e | nextpattern@e | const_expr
    => e)

  ;;; Infix expressions and assignment

  ((asop left) "a type" :inline
    "as" type@ty => (list 'as left ty))

  ((binop left) "an expression"
    ("and" | "or" | "xor"
     | "+" | "-" | "*" | "/" | "%" | "%%" | "+~" | "-~" | "*~" | "/~" | "%~" | "%%~"
     | "<<" | ">>" | "<<~" | ">>~"
     | "==" | "!=" | "<" | "<=" | ">=" | ">" | "==~" | "!=~" | "<~" | "<=~" | ">=~" | ">~")@op
    (do (shanks--check-mixing left 'binop (intern op)))
    ["?"@q] term@r
    => (shanks--binop left op q r))

  ((isop left) "an expression"
    ("is" | "isnt")@op (do (shanks--check-mixing left 'binop (intern op))) term@r
    => (shanks--binop left op nil r))

  (infix "an expression"
    term@e (* (binop e)@e | (isop e)@e | (asop e)@e)
    => e)

  (nextinfix "an expression"
    nextterm@e (* (binop e)@e | (isop e)@e | (asop e)@e)
    => e)

  ((assignop left) "an assignment" :inline
    "=" assignment@r => (list 'assign left r))

  (assignment "an expression"
    infix@e [(assignop e)@e] => e)

  (nextassignment "an expression"
    nextinfix@e [(assignop e)@e] => e)

  ;;; Sequences
  ;;
  ;; A sequence's statements are separated by `;' or newlines (nosemi,
  ;; whose statement starts a line), and nothing follows a jump (return,
  ;; break...).  BLOCK is whether the sequence is a body, whose statements
  ;; are places the debugger can stop.

  (jump "a statement"
    ("return" | "break" | "continue" | "error" | "compile_intrinsic" | "compile_error")@k
    [(rawseq nil)@v]
    => (shanks--jump k v))

  (semi "`;'"
    ";")

  ((semiexpr block) "an expression"
    semi
    (do (when (shanks--peek-nl)
          (shanks--perror "Unexpected semicolon, only use to separate expressions on the same line"))
        (setq l (shanks--line)))
    (assignment@e | jump@e)
    => (shanks--statement e l block))

  ;; A statement with no `;' before it must start a line.
  ((nosemi block) "an expression"
    (do (setq l (shanks--line)) (setq same (not (shanks--peek-nl))))
    (nextassignment@e | jump@e)
    (do (when same (shanks--perror "Use a semi colon to separate expressions on the same line")))
    => (shanks--statement e l block))

  ((rawseq block) "an expression"
    (do (setq l (shanks--line))) (assignment@e | jump@e)
    (do (setq es (list (shanks--statement e l block))))
    (* (if (not (shanks--jump-p (car (last es)))))
       ((semiexpr block)@+es | (nosemi block)@+es))
    => (shanks--make-seq es))

  (seq "an expression"
    (rawseq t)@s => s)

  ((annotatedrawseq block) "an expression"
    [annotations]
    (do (setq l (shanks--line))) (assignment@e | jump@e)
    (do (setq es (list (shanks--statement e l block))))
    (* (if (not (shanks--jump-p (car (last es)))))
       ((semiexpr block)@+es | (nosemi block)@+es))
    => (shanks--make-seq es))

  (annotatedseq "an expression"
    (annotatedrawseq t)@s => s)

  ;;; Methods, fields and entities

  (iftypeguardsingle "a type guard"
    type@s "<:" type@ty => (list 'sub s ty))

  (iftypeguardandext "a type guard"
    "and" iftypeguardsingle@+gs (* "and" iftypeguardsingle@+gs) => gs)

  (iftypeguardorext "a type guard"
    "or" iftypeguardsingle@+gs (* "or" iftypeguardsingle@+gs) => gs)

  (iftypeguard "a type guard"
    iftypeguardsingle@g [iftypeguardandext@ands | iftypeguardorext@ors]
    => (cond (ands (shanks--guard-fold 'and (cons g ands)))
             (ors (shanks--guard-fold 'or (cons g ors)))
             (t g)))

  ((method entity) "a method"
    (do (setq l (shanks--line)))
    ("fun" | "be" | "new")@k [annotations@as] [cap@c | bare@b] ID@n [typeparams@tps]
    ("(" | LPAREN_NEW) [params@ps] ")" [":" type@r]
    ["iftype" iftypeguard@g] ["?"@p] [STRING@doc] ["=>" (rawseq t)@body]
    => (make-shanks-method :kind (intern k) :name (intern n) :tparams tps
                           :params ps :ret r :partial (and p t)
                           :body body :entity entity :doc doc
                           :guarded g :bare b :line l :cap (and c (intern c))
                           :annotations as))

  (field "a field"
    (do (setq l (shanks--line)))
    ("var" | "let" | "embed")@k ID@n ":" type@ty ["=" infix@i] [STRING]
    => (shanks--field k n ty i l))

  ((members entity) "members"
    (* field@+fs) (* (method entity)@+ms)
    => (shanks--set-members entity fs ms))

  (class_def "a type, interface, trait, primitive, class or actor definition"
    (do (setq l (shanks--line)))
    ("type" | "interface" | "trait" | "primitive" | "struct" | "class" | "actor")@k
    [annotations@an] ["@"@api] [cap@c] ID@n [typeparams@tps] ["is" type@p] [STRING@doc]
    (do (shanks--check-entity k api tps p))
    (do (setq e (make-shanks-entity
                 :kind (intern k) :name (intern n) :tparams tps :annotations an
                 :file shanks--file :package shanks--package :line l
                 :cap (and c (intern c)))))
    (members e)
    => (progn
         (if (equal k "type")
             (setf (shanks-entity-alias e) p)
           (setf (shanks-entity-provides e) (and p (shanks--split-provides p))
                 (shanks-entity-doc e) doc))
         e))

  (use_uri "a package name" :inline
    STRING@s => s)

  (ffi_ret_typearg "a type argument"
    (type | typeargliteral | typeargconst) [annotations])

  (ffi_ret_typeargs "type arguments"
    "[" ffi_ret_typearg (* "," ffi_ret_typearg) "]")

  (ffi_param "a parameter"
    ID ":" type [annotations] ["=" defaultarg])

  (ffi_params "parameters"
    (ffi_param | ellipsis) (* "," (ffi_param | ellipsis)))

  (use_ffi "an FFI declaration"
    "@" (ID | STRING) ffi_ret_typeargs ("(" | LPAREN_NEW) [ffi_params] ")" ["?"])

  (use_name "a package alias" :inline
    ID@n "=" => n)

  (use "a use command"
    "use" [use_name@a] (use_uri@pkg | use_ffi) ["if" infix]
    => (shanks--use a pkg))

  (file "a Pony source file"
    [STRING] (* use@+us) (* class_def@+es) EOF
    => (make-shanks-module :uses (delq nil us) :entities es :file shanks--file)))

;;; Entry points

(defun shanks-parse-tokens (tokens &optional file)
  "Parse TOKENS (from `shanks-lex-buffer') into a `shanks-module'."
  (let ((shanks--toks tokens)
        (shanks--pos 0)
        (shanks--file file)
        (shanks--package-aliases nil))
    (let ((module (shanks--g-file)))
      (when (eq module shanks-grammar-nomatch)
        (shanks--perror "expected a class, actor, primitive, trait, interface, struct or type"))
      module)))

(defun shanks-parse-file (path)
  "Parse the Pony source file at PATH."
  (shanks-parse-tokens (shanks-lex-file path) path))

(defun shanks-parse-string (source &optional name)
  "Parse the Pony SOURCE string."
  (shanks-parse-tokens (shanks-lex-string source) name))

(provide 'shanks-parser)

;;; shanks-parser.el ends here
