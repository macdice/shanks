;;; shanks-compile.el --- Compile Pony ASTs to closures  -*- lexical-binding: t -*-

;;; Commentary:

;; The evaluator in shanks-runtime.el walks the AST: each time a node is
;; evaluated it is dispatched on its tag, destructured and its children
;; evaluated the same way.  This file compiles each node, the first time
;; it runs, into a closure (lambda (ENV EXPECT) ...) that holds its
;; children's closures directly, so later runs skip the dispatch.
;;
;; The closures also cache what does not change between runs of the
;; same code: method lookups (a one-entry cache per call site, keyed on
;; the receiver's class), field positions, the resolution of type names
;; in non-generic code, and whether a method body or loop needs to catch
;; `return' or `continue' at all.
;;
;; Node types without a compiler here run through their `shanks-defeval'
;; evaluator, so the two can be mixed freely.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'shanks-runtime)

(defvar shanks--code-cache (make-hash-table :test 'eq :weakness 'key)
  "Compiled closures, by AST node.")

(defmacro shanks-defcompile (tag args &rest body)
  "Define how to compile AST nodes tagged TAG.
ARGS is (NODE); BODY returns a closure (lambda (ENV EXPECT) ...)."
  (declare (indent 2))
  `(put ',tag 'shanks-compile (lambda ,args ,@body)))

(defvar shanks-debug--compiling nil
  "Non-nil to compile stopping points for the debugger into the code.")

(declare-function shanks-debug--statement "shanks-debug" (line env))

(defun shanks--compile (node)
  (let* ((compiler (get (car node) 'shanks-compile))
         (code (if compiler
                   (funcall compiler node)
                 (let ((handler (get (car node) 'shanks-eval)))
                   (unless handler (shanks-fail "cannot evaluate %S" (car node)))
                   (lambda (env expect) (funcall handler node env expect)))))
         (line (and shanks-debug--compiling (gethash node shanks-statement-lines))))
    (if line
        (lambda (env expect)
          (when shanks-debug--active (shanks-debug--statement line env))
          (funcall code env expect))
      code)))

(defsubst shanks-code (node)
  "The compiled closure for NODE."
  (or (gethash node shanks--code-cache)
      (puthash node (shanks--compile node) shanks--code-cache)))

(defun shanks-eval (node env &optional expect)
  "Evaluate the AST NODE in ENV.  EXPECT is the type the context wants."
  (funcall (shanks-code node) env expect))

;;; Simple nodes

(shanks-defcompile seq (node)
  (let ((codes (mapcar #'shanks-code (cdr node))))
    (cond ((null codes) (lambda (_env _expect) shanks-none))
          ((null (cdr codes)) (car codes))
          (t (let ((init (butlast codes)) (last (car (last codes))))
               (lambda (env expect)
                 (dolist (c init) (funcall c env nil))
                 (funcall last env expect)))))))

(shanks-defcompile lit (node)
  (let ((v (cadr node)) (last-expect 'none) (last-value nil))
    (if (not (numberp v))
        (lambda (_env _expect) v)
      (lambda (_env expect)
        (cond ((null expect) v)
              ((eq expect last-expect) last-value)
              (t (setq last-value (shanks-coerce v expect)
                       last-expect expect)
                 last-value))))))

(shanks-defcompile str (node)
  (let ((s (shanks-string-literal (cadr node))))
    (lambda (_env _expect) s)))

(shanks-defcompile this (_node)
  (lambda (env _expect) (car (shanks-env-cell env 'this))))

(shanks-defcompile ref (node)
  (let ((name (cadr node)))
    (lambda (env _expect)
      (let ((cell (shanks-env-cell env name)))
        (if cell
            (let ((v (car cell)))
              (if (eq v shanks-undefined)
                  (shanks-fail "variable %s used before it was assigned" name)
                v))
          (let ((this (car (shanks-env-cell env 'this))))
            (if (and (shanks-obj-p this) (shanks-obj-has-field this name))
                (shanks-field-get this name)
              (shanks-fail "unknown variable %s" name))))))))

(defun shanks--soft-receiver-code (node)
  "Code for the receiver NODE of a method call.
A variable or field not yet assigned yields `shanks-undefined' rather
than an error, since x.create() then constructs a value of x's type."
  (shanks-case node
    ((ref name)
     (lambda (env _expect)
       (let ((cell (shanks-env-cell env name)))
         (if cell (car cell)
           (let ((this (car (shanks-env-cell env 'this))))
             (if (and (shanks-obj-p this) (shanks-obj-has-field this name))
                 (shanks-obj-field this name shanks-undefined)
               (shanks-fail "unknown variable %s" name)))))))
    ((dot (this) name _)
     (lambda (env _expect)
       (let ((this (car (shanks-env-cell env 'this))))
         (if (and (shanks-obj-p this) (shanks-obj-has-field this name))
             (shanks-obj-field this name shanks-undefined)
           (shanks-get-field this name)))))
    (_ (shanks-code node))))

;;; Fields

(defmacro shanks--with-field-index (cache-entity cache-index obj name &rest body)
  "Bind `index' to NAME's position in OBJ's fields, using a per-site cache."
  (declare (indent 4))
  `(let* ((entity (shanks-obj-entity ,obj))
          (index (if (eq entity ,cache-entity) ,cache-index
                   (setq ,cache-entity entity
                         ,cache-index (gethash ,name (shanks--entity-field-index entity))))))
     ,@body))

(shanks-defcompile dot (node)
  (shanks-let (((:case (dot recv-node name _targs)) node))
    (if (eq (car recv-node) 'typeref)
        (let ((handler (get 'dot 'shanks-eval)))
          (lambda (env expect) (funcall handler node env expect)))
      (let ((rc (shanks-code recv-node)) (ce nil) (ci nil))
        (lambda (env _expect)
          (let ((recv (funcall rc env nil)))
            (if (shanks-obj-p recv)
                (shanks--with-field-index ce ci recv name
                  (if index
                      (let ((v (aref (shanks-obj-fields recv) index)))
                        (if (eq v shanks-undefined)
                            (shanks-fail "field %s read before it was set" name)
                          v))
                    (shanks-get-field recv name)))
              (shanks-get-field recv name))))))))

;;; Assignment

(shanks-defcompile assign (node)
  (shanks-let (((:case (assign lhs rhs)) node))
    (shanks-case lhs
      ((ref name)
       (let ((rc (shanks-code rhs))
             (cache (vector nil nil nil))
             (general (let ((h (get 'assign 'shanks-eval)))
                        (lambda (env expect) (funcall h node env expect)))))
         (lambda (env expect)
           (let ((cell (shanks-env-cell env name)))
             (if cell
                 (let* ((type (cdr cell))
                        (v (funcall rc env type))
                        (old (car cell)))
                   (setcar cell (if type (shanks-coerce v type) (shanks-finalize v)))
                   old)
               (let ((this (car (shanks-env-cell env 'this))))
                 (if (and (shanks-obj-p this) (shanks-obj-has-field this name))
                     ;; A field named without `this.'.
                     (shanks--field-assign this name rc env
                                           cache)
                   (funcall general env expect))))))))
      (((let var) name type)
       (let ((rc (shanks-code rhs)))
         (if (null type)
             (lambda (env _expect)
               (shanks-env-define env name shanks-undefined nil)
               (shanks-env-define env name (shanks-finalize (funcall rc env nil)) nil)
               shanks-none)
           (lambda (env _expect)
             (let ((rtype (shanks-resolve-type type (shanks-env-targs env))))
               (shanks-env-define env name shanks-undefined rtype)
               (shanks-env-define env name (shanks-coerce (funcall rc env rtype) rtype) rtype)
               shanks-none)))))
      ((dot (this) name _)
       (let ((rc (shanks-code rhs))
             (cache (vector nil nil nil)))
         (lambda (env _expect)
           (let ((this (car (shanks-env-cell env 'this))))
             (if (not (shanks-obj-p this))
                 (shanks-fail "cannot assign to field %s of %s" name (shanks-describe this))
               (shanks--field-assign this name rc env
                                     cache))))))
      (_ (let ((h (get 'assign 'shanks-eval)))
           (lambda (env expect) (funcall h node env expect)))))))

(defun shanks--field-assign (obj name rc env cache)
  "Assign to OBJ's field NAME the value of the closure RC, as Pony does.
CACHE is a per-site vector [ENTITY INDEX TYPE] for non-generic objects."
  (let* ((entity (shanks-obj-entity obj))
         (generic (shanks-obj-targs obj))
         index type)
    (if (and (not generic) (eq (aref cache 0) entity))
        (setq index (aref cache 1) type (aref cache 2))
      (setq index (gethash name (shanks--entity-field-index entity)))
      (unless index (shanks-fail "%s has no field %s" (shanks-describe obj) name))
      (setq type (let ((ty (shanks-entity-field-type entity name)))
                   (and ty (shanks-resolve-type ty (shanks-obj-targs obj)))))
      (unless generic (aset cache 0 entity) (aset cache 1 index) (aset cache 2 type)))
    (let* ((v (funcall rc env type))
           (fields (shanks-obj-fields obj))
           (old (aref fields index)))
      (aset fields index (if type (shanks-coerce v type) v))
      old)))

;;; Control flow

(shanks-defcompile if (node)
  (let ((clauses (mapcar (lambda (c) (cons (shanks-code (car c)) (shanks-code (cdr c))))
                         (nth 1 node)))
        (else (and (nth 2 node) (shanks-code (nth 2 node)))))
    (lambda (env expect)
      (let ((rest clauses) (result 'shanks--none-yet))
        (while (and rest (eq result 'shanks--none-yet))
          (let ((c (funcall (caar rest) env nil)))
            (cond ((eq c t) (setq result (funcall (cdar rest) env expect)))
                  ((null c))
                  (t (shanks-fail "condition is %s, not Bool" (shanks-describe c)))))
          (setq rest (cdr rest)))
        (if (eq result 'shanks--none-yet)
            (if else (funcall else env expect) shanks-none)
          result)))))

(defun shanks--fast-while (test step may-continue)
  "Like `shanks--run-while' without the else clause; return the result or
`shanks--no-value'.  Without a possible `continue', skip catching it."
  (catch 'shanks-break
    (let ((phase 'test) (value nil))
      (if (not may-continue)
          (progn
            (unless (shanks-truthy (funcall test) nil) (throw 'shanks-break shanks--no-value))
            (while t
              (setq value (funcall step))
              (unless (shanks-truthy (funcall test) nil)
                (throw 'shanks-break value))))
        (while t
          (unless (shanks--catch-continue
                   (if (eq phase 'test)
                       (if (shanks-truthy (funcall test) nil)
                           (setq phase 'step)
                         (throw 'shanks-break shanks--no-value))
                     (setq value (funcall step))
                     (unless (shanks-truthy (funcall test) nil)
                       (throw 'shanks-break value))))
            (setq phase 'test)))))))

(shanks-defcompile while (node)
  (shanks-let (((:case (while cond body else)) node))
    (let ((cc (shanks-code cond)) (bc (shanks-code body))
          (ec (and else (shanks-code else)))
          (may-continue (or (shanks--may-continue cond) (shanks--may-continue body))))
      (lambda (env expect)
        (let ((r (shanks--fast-while (lambda () (funcall cc env nil))
                                     (lambda () (funcall bc env expect))
                                     may-continue)))
          (if (eq r shanks--no-value)
              (if ec (funcall ec env expect) shanks-none)
            r))))))

(shanks-defcompile for (node)
  (shanks-let (((:case (for pattern iter-node body else)) node))
    (if (eq (car iter-node) 'tuple)
        (let ((h (get 'for 'shanks-eval)))
          (lambda (env expect) (funcall h node env expect)))
      (let ((ic (shanks-code iter-node)) (bc (shanks-code body))
            (ec (and else (shanks-code else)))
            (may-continue (shanks--may-continue body)))
        (lambda (env expect)
          (let* ((iter (shanks-iterator-of (funcall ic env nil)))
                 (fns (shanks--iterator-functions iter))
                 (has-next (car fns)) (next (cdr fns))
                 (safe (shanks--safe-iterator-p iter))
                 (r (shanks--fast-while
                     (lambda () (and (funcall has-next) t))
                     (lambda ()
                       (if safe
                           (shanks-bind-pattern pattern (funcall next) env)
                         (let ((v (catch 'shanks-error (cons 'ok (funcall next)))))
                           (unless (eq (car-safe v) 'ok)
                             (throw 'shanks-break shanks--no-value))
                           (shanks-bind-pattern pattern (cdr v) env)))
                       (funcall bc env expect))
                     may-continue)))
            (if (eq r shanks--no-value)
                (if ec (funcall ec env expect) shanks-none)
              r)))))))

(defvar shanks--safe-iterators)

(defun shanks--safe-iterator-p (iter)
  (and (shanks-nat-p iter)
       (or (memq (shanks-nat-type iter) '(Range Reverse))
           (gethash iter shanks--safe-iterators))))

;;; Operators

(dolist (entry shanks-number-types)
  (let ((bits (nth 1 entry)) (signed (nth 2 entry)))
    (put (car entry) 'shanks-lo (if signed (- (ash 1 (1- bits))) 0))
    (put (car entry) 'shanks-hi (if signed (1- (ash 1 (1- bits))) (1- (ash 1 bits))))))

(defsubst shanks--wrap-int (type n)
  "N wrapped to the integer TYPE: usually it is already in range."
  (if (and (<= (get type 'shanks-lo) n) (<= n (get type 'shanks-hi)))
      n
    (shanks-wrap type n)))

(defconst shanks--fast-ops '(+ - * / % %% < <= > >= == != +~ -~ *~ /~ %~ %%~
                                <~ <=~ >~ >=~ ==~ !=~)
  "Operators with an inline path for two numbers of the same type.")

(defun shanks--fast-op-fn (op)
  "A function (TYPE X Y) applying OP to two numbers of the same TYPE,
returning `slow' when the general path is needed."
  (shanks-case (shanks--base-op op)
    ('+ (lambda (type x y)
          (cond ((not (floatp x)) (cons type (shanks--wrap-int type (+ x y))))
                ((eq type 'F32) (cons type (shanks-f32-round (+ x y))))
                (t (cons type (+ x y))))))
    ('- (lambda (type x y)
          (cond ((not (floatp x)) (cons type (shanks--wrap-int type (- x y))))
                ((eq type 'F32) (cons type (shanks-f32-round (- x y))))
                (t (cons type (- x y))))))
    ('* (lambda (type x y)
          (cond ((not (floatp x)) (cons type (shanks--wrap-int type (* x y))))
                ((eq type 'F32) (cons type (shanks-f32-round (* x y))))
                (t (cons type (* x y))))))
    ('/ (lambda (type x y)
          (cond ((floatp x) 'slow)
                ((= y 0) (cons type 0))
                (t (cons type (shanks--wrap-int type (truncate x y)))))))
    ('% (lambda (type x y)
          (cond ((floatp x) 'slow)
                ((= y 0) (cons type 0))
                (t (cons type (% x y))))))
    ('%% (lambda (type x y)
           (cond ((floatp x) 'slow)
                 ((= y 0) (cons type 0))
                 (t (cons type (mod x y))))))
    ('< (lambda (_type x y) (< x y)))
    ('<= (lambda (_type x y) (<= x y)))
    ('> (lambda (_type x y) (> x y)))
    ('>= (lambda (_type x y) (>= x y)))
    ('== (lambda (_type x y) (= x y)))
    ;; Floats as ponyc's gen_ne: false if either is NaN (see shanks-float-op).
    ('!= (lambda (_type x y) (if (floatp x) (or (< x y) (> x y)) (/= x y))))
    (_ (lambda (_type _x _y) 'slow))))

(shanks-defcompile binop (node)
  (shanks-let (((:case (binop op l r)) node))
    (if (or (memq op '(and or is isnt)) (eq (car r) 'tuple)
            (not (memq op shanks--fast-ops)))
        (let ((h (get 'binop 'shanks-eval)))
          (lambda (env expect) (funcall h node env expect)))
      (let* ((lc (shanks-code l)) (rc (shanks-code r))
             (method-name (cdr (assq op shanks--operator-methods)))
             (ce nil) (cm nil)
             (arith (not (memq (shanks--base-op op) '(== != < <= > >=))))
             (fast (shanks--fast-op-fn op)))
        (lambda (env expect)
          (let ((a (funcall lc env (and arith expect))))
            (if (consp a)
                ;; A typed number: the right side takes its type.
                (let ((b (funcall rc env (shanks-nom (car a)))))
                  (if (and (consp b) (eq (car a) (car b)))
                      (let ((r (funcall fast (car a) (cdr a) (cdr b))))
                        (if (eq r 'slow) (shanks-binop op a b) r))
                    (shanks--finish-binop op a b arith expect)))
              (if (and (shanks-obj-p a) method-name)
                  ;; An operator on an object: a.add(b) and friends.
                  (let* ((entity (shanks-obj-entity a))
                         (method (if (eq entity ce) cm
                                   (let ((m (shanks-find-method entity method-name
                                                                (shanks-obj-targs a))))
                                     (unless (shanks-entity-specialisations entity)
                                       (setq ce entity cm m))
                                     m))))
                    (if (and method (eq (shanks-method-kind method) 'fun)
                             (= 1 (length (shanks-method-params method))))
                        (let* ((types (cdr (shanks-method-param-types method a nil)))
                               (b (shanks-coerce (funcall rc env (car types)) (car types))))
                          (shanks-invoke a method (list b) nil nil types))
                      (shanks--finish-binop op a (funcall rc env (and arith expect)) arith expect)))
                (let ((b (funcall rc env (and arith expect))))
                  (shanks--finish-binop op a b arith expect))))))))))

(defun shanks--finish-binop (op a b arith expect)
  "The general case of a binary operator, as in the `binop' evaluator."
  (when (and (numberp a) (consp b))
    (setq a (shanks-num (car b) a)))
  (when (and arith (numberp a) (numberp b) expect)
    (setq a (shanks-coerce a expect) b (shanks-coerce b expect)))
  (shanks-binop op a b))

;;; Calls

(defun shanks--fallback (node)
  "A closure that evaluates NODE with its `shanks-defeval' evaluator."
  (let ((h (get (car node) 'shanks-eval)))
    (lambda (env expect) (funcall h node env expect))))

(defun shanks--eval-arg-codes (codes types env)
  "Evaluate the closures CODES expecting TYPES, coercing to them."
  (let ((result nil))
    (while codes
      (let ((ty (car types)))
        (push (shanks-coerce (funcall (car codes) env ty) ty) result))
      (setq codes (cdr codes) types (cdr types)))
    (nreverse result)))

(defun shanks--coerce-list (values types)
  (let ((result nil))
    (while values
      (push (shanks-coerce (car values) (car types)) result)
      (setq values (cdr values) types (cdr types)))
    (nreverse result)))

(defun shanks--method-call-code (node recv-node name args)
  "Compile a call recv.name(args) with positional arguments only."
  (let ((rc (shanks--soft-receiver-code recv-node))
        (pure (shanks--pure-node-p recv-node))
        (codes (mapcar #'shanks-code args))
        (line (gethash node shanks-node-lines))
        (slow (shanks--fallback node))
        (cache-entity nil) (cache-method nil)
        (cache-type nil) (cache-native nil))
    (lambda (env expect)
      (let* ((shanks--line (or line shanks--line))
             (pre (unless pure (shanks--eval-arg-codes codes nil env)))
             (recv (funcall rc env nil)))
        (cond
         ((eq recv shanks-undefined)
          (if pure (funcall slow env expect)
            (shanks-fail "variable %s used before it was assigned" name)))
         ;; A method of a user-defined class.
         ((shanks-obj-p recv)
          (let* ((entity (shanks-obj-entity recv))
                 (method (if (eq entity cache-entity) cache-method
                           (let ((m (shanks-find-method entity name (shanks-obj-targs recv))))
                             (unless (shanks-entity-specialisations entity)
                               (setq cache-entity entity cache-method m))
                             m))))
            (if (and method (eq (shanks-method-kind method) 'fun))
                (let* ((types (cdr (shanks-method-param-types method recv nil)))
                       (vals (if pure (shanks--eval-arg-codes codes types env)
                               (shanks--coerce-list pre types))))
                  (shanks-invoke recv method vals nil nil types))
              (if pure (funcall slow env expect)
                (shanks-call-with-values recv name pre nil nil)))))
         ;; A built-in type's method.
         ((and (not (shanks-fn-p recv))
               (let ((type (shanks-type-name recv)))
                 (or (eq type cache-type)
                     (progn (setq cache-type type
                                  cache-native (shanks-native-method type name))
                            t))))
          (if cache-native
              (let ((vals (if pure
                              (let ((d (and (shanks-nat-p recv) (car (shanks-nat-targs recv)))))
                                (shanks--eval-arg-codes codes (and d (make-list (length codes) d))
                                                        env))
                            pre)))
                (when (and (not pure) (shanks-nat-p recv) (shanks-nat-targs recv))
                  (setq vals (shanks--coerce-list
                              vals (make-list (length vals) (car (shanks-nat-targs recv))))))
                (apply (car cache-native) recv vals))
            (if pure (funcall slow env expect)
              (shanks-call-with-values recv name pre nil nil))))
         (t (if pure (funcall slow env expect)
              (shanks-call-with-values recv name pre nil nil))))))))

(defun shanks--static-call-code (node type name args sugar)
  "Compile Type.name(args) or Type(args), caching the type's lookup in
non-generic code."
  (let ((codes (mapcar #'shanks-code args))
        (line (gethash node shanks-node-lines))
        (cached nil))                 ; (ENTITY CTOR TYPES ETARGS) when fixed
    (lambda (env _expect)
      (let ((shanks--line (or line shanks--line))
            (targs (shanks-env-targs env)))
        (if (and cached (null targs))
            (shanks-let (((entity ctor types etargs) cached))
              (ignore ctor)
              (shanks-construct entity name (shanks--eval-arg-codes codes types env)
                                nil etargs nil))
          (let* ((rtype (shanks-resolve-type type targs))
                 (found (shanks-lookup-type rtype)))
            ;; Cache plain constructor calls of non-generic classes.
            (when (and (null targs) (eq (car found) 'entity)
                       (let* ((entity (cdr found))
                              (ctor (progn (shanks-link-entity entity)
                                           (gethash name (shanks-entity-methods entity)))))
                         (and ctor (eq (shanks-method-kind ctor) 'new)
                              (memq (shanks-entity-kind entity) '(class struct actor))
                              (null (shanks-entity-tparams entity))
                              (null (shanks-method-tparams ctor))
                              (not (and sugar (null (shanks-method-params ctor))
                                        (shanks-find-method entity 'apply))))))
              (let* ((entity (cdr found))
                     (ctor (gethash name (shanks-entity-methods entity))))
                (setq cached (list entity ctor
                                   (mapcar (lambda (p) (shanks-resolve-type (nth 1 p) nil))
                                           (shanks-method-params ctor))
                                   nil))))
            (shanks-call-type-nodes rtype name args nil nil env sugar)))))))

(shanks-defcompile call (node)
  (shanks-let (((:case (call f args named)) node))
    (shanks-case f
      ((dot (typeref type) name targs) :if (and (null named) (null targs))
       (shanks--static-call-code node type name args nil))
      ((typeref type) :if (null named)
       (shanks--static-call-code node type 'create args t))
      ((dot (this) name targs) :if targs
       ;; foo[A](args): a local holding a lambda (foo.apply[A](args)),
       ;; which can't share a name with a method, or this.foo[A](args).
       (let ((local (shanks--fallback (list 'call (list 'dot (list 'ref name) 'apply targs) args named)))
             (slow (shanks--fallback node)))
         (lambda (env expect)
           (if (shanks-env-cell env name)
               (funcall local env expect)
             (funcall slow env expect)))))
      ((dot recv-node name targs) :if (and (null named) (null targs) (not (eq (car recv-node) 'typeref)))
       (shanks--method-call-code node recv-node name args))
      ((ref name) :if (null named)
       ;; foo(args): a local holding a lambda, or this.foo(args).
       (let ((method-code (shanks--method-call-code node '(this) name args))
             (slow (shanks--fallback node)))
         (lambda (env expect)
           (if (or (shanks-env-cell env name)
                   (let ((this (car (shanks-env-cell env 'this))))
                     (or (not (shanks-obj-p this)) (shanks-obj-has-field this name))))
               (funcall slow env expect)
             (funcall method-code env expect)))))
      (_ (shanks--fallback node)))))

(provide 'shanks-compile)

;;; shanks-compile.el ends here
