;;; shanks-runtime.el --- Values, types and evaluation for Pony  -*- lexical-binding: t -*-

;;; Commentary:

;; How Pony values are represented in Emacs Lisp:
;;
;;   Bool              t and nil
;;   U8 ... F64        (TYPE . NUMBER), e.g. (U8 . 255)
;;   number literal    a bare Lisp number, not yet given a type.  It
;;                     takes its type from where it is used, and is
;;                     I64 or F64 if nothing says otherwise.
;;   String            `shanks-str', holding a mutable unibyte string
;;   tuples            `shanks-tuple'
;;   objects           `shanks-obj' (classes, actors, primitives)
;;   built-in objects  `shanks-nat' (Array, Map, Env, None, ...)
;;   lambdas           `shanks-fn'
;;
;; Reference capabilities are not checked: they are a compile-time
;; discipline and have no run-time representation in Pony either.
;; Types are used at run time only where they change behaviour:
;; giving number literals their types, `match' and `as'.
;;
;; Actors run on a single-threaded scheduler with one global FIFO
;; queue of messages.  That is one of the schedules Pony allows, so
;; programs behave as they would under ponyc, minus parallelism.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'subr-x)
(require 'shanks-parser)

(define-error 'shanks-runtime-error "Pony runtime error")

;;; Value types

(cl-defstruct (shanks-str (:constructor shanks-str--make (raw)))
  raw                 ; unibyte string
  (pending nil)       ; strings appended since, most recent first
  (plen 0))           ; their total length

;; Appending to a String only records the new bytes: they are joined
;; when the data is next read, so building a string piece by piece is
;; linear rather than quadratic.

(defun shanks-str-data (s)
  "The bytes of the Pony String S, as a unibyte string."
  (let ((pending (shanks-str-pending s)))
    (when pending
      (setf (shanks-str-raw s)
            (apply #'concat (shanks-str-raw s) (nreverse pending)))
      (setf (shanks-str-pending s) nil)
      (setf (shanks-str-plen s) 0)))
  (shanks-str-raw s))

(defun shanks--set-str-data (s value)
  (setf (shanks-str-raw s) value)
  (setf (shanks-str-pending s) nil)
  (setf (shanks-str-plen s) 0)
  value)

(gv-define-simple-setter shanks-str-data shanks--set-str-data)

(defun shanks-str-append (s bytes)
  "Append the unibyte string BYTES to the Pony String S."
  (push bytes (shanks-str-pending s))
  (setf (shanks-str-plen s) (+ (shanks-str-plen s) (length bytes))))

(defsubst shanks-str-size (s)
  (+ (length (shanks-str-raw s)) (shanks-str-plen s)))

(cl-defstruct (shanks-tuple (:constructor shanks-tuple (elems)))
  elems)                                ; a vector

(cl-defstruct shanks-obj
  entity fields targs env)

(cl-defstruct shanks-nat
  type targs data)

(cl-defstruct shanks-fn
  name                                  ; for error messages
  params                                ; list of (NAME TYPE DEFAULT) or nil
  function)                             ; (lambda (ARGS NAMED) ...)

(defvar shanks--string-literals (make-hash-table :test 'equal)
  "String literals, interned so that equal literals are identical.")

(defun shanks-string (s)
  "Make a Pony String from the Lisp string S.
Multibyte text is encoded as UTF-8."
  (shanks-str--make (if (multibyte-string-p s)
                        (encode-coding-string s 'utf-8)
                      (copy-sequence s))))

(defun shanks-string-literal (bytes)
  (or (gethash bytes shanks--string-literals)
      (puthash bytes (shanks-str--make bytes) shanks--string-literals)))

(defun shanks-string-text (str)
  "Return the text of the Pony String STR as a decoded Lisp string."
  (decode-coding-string (shanks-str-data str) 'utf-8))

(defconst shanks-undefined (make-symbol "undefined")
  "Value of a field or variable that has not been assigned yet.")

;;; Errors

(defvar shanks--line nil "The source line of the call being evaluated.")

(defvar shanks--call-stack nil
  "The Pony methods being run, innermost first, as (RECEIVER . METHOD).")

(defvar shanks--error-stack nil
  "The Pony call stack when the last run-time error was signalled.")

(defvar shanks--current-method nil
  "A description of the method being run, for error messages.")

(defvar shanks-debug--active nil
  "Non-nil while a program runs under the debugger (see shanks-debug.el).")

(declare-function shanks-debug--error-stop "shanks-debug" (message))
(declare-function shanks-debug--wrap-message "shanks-debug" (thunk actor method args))
(declare-function shanks-debug--note-actor "shanks-debug" (actor))

(defun shanks-fail (fmt &rest args)
  "Signal a run-time error: something ponyc would have rejected."
  (when (and shanks-debug--active shanks--call-stack)
    (shanks-debug--error-stop (apply #'format fmt args)))
  (setq shanks--error-stack
        (mapcar (lambda (f) (shanks--method-description (car f) (cdr f)))
                shanks--call-stack))
  (signal 'shanks-runtime-error
          (list (concat (apply #'format fmt args)
                        (if shanks--current-method
                            (format " (in %s%s)" (shanks--context-description)
                                    (if shanks--line (format ", line %d" shanks--line) ""))
                          "")))))

(defun shanks--context-description ()
  (let ((c shanks--current-method))
    (if (and (consp c) (shanks-method-p (cdr c)))
        (shanks--method-description (car c) (cdr c))
      c)))

(defmacro shanks-pony-error ()
  "Raise a Pony `error', to be caught by `try' or a partial call."
  '(throw 'shanks-error nil))

;;; Numbers

(defconst shanks-number-types
  ;; name   bits signed float
  '((U8 8 nil nil) (U16 16 nil nil) (U32 32 nil nil) (U64 64 nil nil)
    (U128 128 nil nil) (ULong 64 nil nil) (USize 64 nil nil)
    (I8 8 t nil) (I16 16 t nil) (I32 32 t nil) (I64 64 t nil)
    (I128 128 t nil) (ILong 64 t nil) (ISize 64 t nil)
    (F32 32 t t) (F64 64 t t)))

(dolist (entry shanks-number-types)
  (put (car entry) 'shanks-number-info (cdr entry)))
(defsubst shanks-number-type-info (type)
  (and (symbolp type) (get type 'shanks-number-info)))
(defsubst shanks-number-type-p (type) (shanks-number-type-info type))
(defsubst shanks-float-type-p (type) (nth 2 (shanks-number-type-info type)))

(defsubst shanks-nom (name)
  "A shared (nom NAME nil) type for NAME."
  (or (get name 'shanks-nom)
      (put name 'shanks-nom (list 'nom name nil))))

(defsubst shanks-num-p (v)
  "Non-nil if V is a Pony number, typed or literal."
  (or (consp v) (numberp v)))

(defsubst shanks-num-val (v)
  "The Lisp number inside the Pony number V."
  (if (consp v) (cdr v) v))

(defun shanks-f32-round (x)
  "Round the float X to single precision."
  (if (or (= x 0.0) (isnan x) (= x 1.0e+INF) (= x -1.0e+INF))
      x
    (let* ((fe (frexp x))
           (m (car fe)) (e (cdr fe)))
      (ldexp (/ (fround (* m 16777216.0)) 16777216.0) e))))

(defun shanks-wrap (type n)
  "Wrap or convert the Lisp number N to fit the Pony number TYPE."
  (let ((info (shanks-number-type-info type)))
    (if (nth 2 info)
        (let ((f (float n)))
          (if (eq type 'F32) (shanks-f32-round f) f))
      (let* ((bits (car info))
             (i (if (floatp n)
                    (cond ((isnan n) 0)
                          ((= n 1.0e+INF) (if (nth 1 info) (1- (ash 1 (1- bits))) (1- (ash 1 bits))))
                          ((= n -1.0e+INF) (if (nth 1 info) (- (ash 1 (1- bits))) 0))
                          (t (truncate n)))
                  n))
             (m (logand i (1- (ash 1 bits)))))
        (if (and (nth 1 info) (>= m (ash 1 (1- bits))))
            (- m (ash 1 bits))
          m)))))

(defun shanks-num (type n)
  "Make a Pony number of TYPE from the Lisp number N."
  (cons type (shanks-wrap type n)))

(defun shanks-finalize (v)
  "Give a number literal its default type (I64 or F64).
Other values, and tuples containing literals, are handled too."
  (cond ((integerp v) (shanks-num 'I64 v))
        ((floatp v) (cons 'F64 v))
        ((shanks-tuple-p v)
         (shanks-tuple (cl-map 'vector #'shanks-finalize (shanks-tuple-elems v))))
        (t v)))

(defun shanks-num-type (v)
  "The Pony type of number V, giving literals their default type."
  (cond ((consp v) (car v))
        ((integerp v) 'I64)
        (t 'F64)))

(defun shanks-int-value (v)
  "Return V as a Lisp integer, for indices and sizes."
  (let ((n (shanks-num-val v)))
    (if (integerp n) n (truncate n))))

(defun shanks-usize (n) (shanks-num 'USize n))
(defun shanks-isize (n) (shanks-num 'ISize n))

;;; Global tables

(defvar shanks-entities (make-hash-table :test 'eq)
  "User-defined types: name -> `shanks-entity'.")

(defvar shanks-native-types (make-hash-table :test 'eq)
  "Built-in types: name -> plist (:methods H :ctors H :fields F :kind K).")

(defvar shanks--primitive-instances (make-hash-table :test 'eq))

(defvar shanks-none nil "The None value.")
(defvar shanks-exit-code 0 "The exit code the program has set.")
(defvar shanks-native-aliases nil "Type aliases from the standard library.")
(defvar shanks--native-targs nil
  "Type arguments of the native method being called, e.g. A in read_int[A].")

(defvar shanks--generic-primitives (make-hash-table :test 'equal)
  "Instances of user-defined primitives, by (ENTITY . TYPE-ARGUMENTS).")

(defvar shanks--package-entities (make-hash-table :test 'equal)
  "Entities by (PACKAGE . NAME), so that each package sees its own types.")

(defvar shanks--missing-packages nil
  "Packages the program uses that could not be found.")

(defvar shanks--current-file nil
  "The source file whose code is running: `use' clauses are per file.")

(defvar shanks--current-package nil
  "The package whose code is running, for looking up type names.")

(defvar shanks--package-uses (make-hash-table :test 'equal)
  "Maps a source file to the packages it uses without an alias.")

(defvar shanks--alias-table (make-hash-table :test 'equal)
  "Maps (FILE . ALIAS) to the package a `use alias = ...' names.")

(defun shanks--split-qualified (name)
  "If NAME is `alias.Type', return (ALIAS . Type), else nil."
  (let ((cached (get name 'shanks-qualified)))
    (if cached
        (and (consp cached) cached)
      (let* ((s (symbol-name name))
             (r (when (string-match "\\`\\([a-z_][A-Za-z0-9_]*\\)\\.\\(.+\\)\\'" s)
                  (cons (match-string 1 s) (intern (match-string 2 s))))))
        (put name 'shanks-qualified (or r 'none))
        r))))

(defun shanks-canonical-name (name)
  "Resolve NAME, as written in the current package, to a type's real name.
Handles `alias.Type' and types private to the current package."
  (let ((q (and (symbolp name) (shanks--split-qualified name))))
    (if q
        (let* ((pkg (gethash (cons shanks--current-file (car q)) shanks--alias-table))
               (e (and pkg (gethash (cons pkg (cdr q)) shanks--package-entities))))
          (if e (shanks-entity-name e) (cdr q)))
      (let ((e (and shanks--current-package
                    (or (gethash (cons shanks--current-package name) shanks--package-entities)
                        ;; Then the packages this one uses without an alias.
                        (cl-some (lambda (pkg) (gethash (cons pkg name) shanks--package-entities))
                                 (gethash shanks--current-file shanks--package-uses))))))
        (if e (shanks-entity-name e) name)))))

(defun shanks-canonical-type (type)
  "TYPE with every name resolved in the current package."
  (shanks-case type
    ((nom name args)
     (let ((canon (shanks-canonical-name name)))
       (if (and (eq canon name) (null args))
           type
         (list 'nom canon (mapcar #'shanks-canonical-type args)))))
    (((union isect ttuple arrow)@tag . ts)
     (cons tag (mapcar #'shanks-canonical-type ts)))
    ((lambdatype params ret)
     (list 'lambdatype (mapcar #'shanks-canonical-type params) (shanks-canonical-type ret)))
    (_ type)))

(defun shanks-find-entity (name)
  "The user-defined type called NAME, as seen from the current package."
  (or (gethash (shanks-canonical-name name) shanks-entities)
      (gethash name shanks-entities)))

(defun shanks-register-entity (entity)
  "Register ENTITY.  If its name is taken by another package's type, it
gets a unique name such as `Map@persistent'."
  (let ((pkg (shanks-entity-package entity))
        (name (shanks-entity-name entity)))
    (when (or (gethash name shanks-entities)
              (let ((native (gethash name shanks-native-types)))
                (and native (not (plist-get native :fallback))
                     (not (equal pkg "$main")))))
      (setq name (intern (format "%s@%s" name
                                 (file-name-nondirectory (directory-file-name pkg)))))
      (setf (shanks-entity-name entity) name))
    (puthash (cons pkg (intern (replace-regexp-in-string "@.*" "" (symbol-name name))))
             entity shanks--package-entities)
    (puthash name entity shanks-entities)))

;;; Environments
;;
;; An environment is a list of frames.  A frame is a one-element list
;; holding an alist from symbols to cells (VALUE . TYPE), where TYPE is
;; the declared type or nil.  Frames are small, so alists beat hash
;; tables here.  The first frame holds `this' and the type arguments
;; in scope under the keys `this' and `%targs'.

(defsubst shanks-env-new (parent)
  (cons (list nil) parent))

(defsubst shanks-env-cell (env name)
  (let ((cell nil))
    (while (and env (not cell))
      (setq cell (cdr (assq name (caar env))))
      (setq env (cdr env)))
    cell))

(defun shanks-env-define (env name value &optional type)
  (let* ((frame (car env))
         (entry (assq name (car frame))))
    (if entry
        (setcdr entry (cons value type))
      (setcar frame (cons (cons name (cons value type)) (car frame))))))

(defun shanks-env-this (env)
  (car (shanks-env-cell env 'this)))

(defun shanks-env-targs (env)
  (car (shanks-env-cell env '%targs)))

(defun shanks-env-flatten (env)
  "Copy ENV into a single new frame.  Used when capturing for lambdas."
  (let ((alist nil))
    (dolist (frame env)
      (dolist (entry (car frame))
        (unless (assq (car entry) alist)
          (push (cons (car entry) (cons (cadr entry) (cddr entry))) alist))))
    (list (list alist))))

;;; Types at run time

(defconst shanks--numeric-type-names (mapcar #'car shanks-number-types))

(defun shanks-resolve-type (type targs)
  "Substitute the type arguments in TARGS (an alist) into TYPE."
  (shanks-case type
    ('nil nil)
    ((nom name args)
     (let ((bound (assq name targs)))
       (cond ((and bound (null args)) (cdr bound))
             (args (list 'nom name (mapcar (lambda (a) (shanks-resolve-type a targs)) args)))
             (t type))))
    ((arrow _ right) (shanks-resolve-type right targs))
    (((union isect ttuple)@tag . ts)
     (cons tag (mapcar (lambda (a) (shanks-resolve-type a targs)) ts)))
    (_ type)))

(defun shanks-expand-alias (type)
  "If TYPE names a type alias, return what it stands for.
Names are also resolved to the real names of the types they refer to."
  (if (not (eq (car-safe type) 'nom))
      type
    (let* ((canon (shanks-canonical-name (nth 1 type)))
           (type (if (eq canon (nth 1 type)) type (list 'nom canon (nth 2 type))))
           (r (shanks--expand-user-alias type)))
      (let ((native (and (eq (car-safe r) 'nom)
                         (assq (nth 1 r) shanks-native-aliases))))
        (if (and native (not (memq (nth 1 r) '(Stringable ByteSeqIter))))
            (cdr native)
          r)))))

(defun shanks--expand-user-alias (type)
  (let ((seen 0))
    (while (and (eq (car-safe type) 'nom)
                (let ((e (shanks-find-entity (nth 1 type))))
                  (and e (eq (shanks-entity-kind e) 'type)))
                (< (cl-incf seen) 50))
      (let* ((e (shanks-find-entity (nth 1 type)))
             (params (shanks-entity-tparams e))
             (targs (cl-mapcar (lambda (p a) (cons (car p) a)) params (nth 2 type)))
             (body (let ((shanks--current-package (shanks-entity-package e))
                         (shanks--current-file (shanks-entity-file e)))
                     (shanks-canonical-type (shanks-entity-alias e)))))
        (setq type (shanks-resolve-type body targs))))
    type))

(defvar shanks--literal-target-cache (make-hash-table :test 'equal)
  "Memoised results of `shanks--literal-target'.")

(defun shanks--literal-target (type)
  "If a number literal coerced to TYPE gets a definite numeric type,
return (INT-TYPE . FLOAT-TYPE) candidates as a cons, else nil."
  (let ((cached (gethash type shanks--literal-target-cache 'none)))
    (if (eq cached 'none)
        (puthash type (shanks--compute-literal-target type) shanks--literal-target-cache)
      cached)))

(defun shanks--compute-literal-target (type)
  (let ((ints nil) (floats nil))
    (cl-labels ((walk (ty)
                  (setq ty (shanks-expand-alias ty))
                  (shanks-case ty
                    ((nom name _)
                     (when (shanks-number-type-p name)
                       (if (shanks-float-type-p name) (push name floats) (push name ints))))
                    ((union . ts) (mapc #'walk ts))
                    ((isect . ts) (mapc #'walk ts))
                    ((arrow _ r) (walk r)))))
      (walk type))
    (when (or ints floats)
      (cons (and (= (length (delete-dups ints)) 1) (car ints))
            (and (= (length (delete-dups floats)) 1) (car floats))))))

(defun shanks-coerce (v type)
  "Give V the type TYPE if V is a number literal and TYPE fixes one.
TYPE must already be resolved."
  (cond
   ((or (null type) (consp v) (memq v '(t nil))) v)
   ((integerp v)
    (let ((target (shanks--literal-target type)))
      (cond ((null target) v)
            ((car target) (shanks-num (car target) v))
            ((cdr target) (shanks-num (cdr target) v))
            (t v))))
   ((floatp v)
    (let ((target (shanks--literal-target type)))
      (if (and target (cdr target)) (shanks-num (cdr target) v) v)))
   ((shanks-tuple-p v)
    (let ((ty (shanks-expand-alias type)))
      (if (and (eq (car-safe ty) 'ttuple)
               (= (length (cdr ty)) (length (shanks-tuple-elems v))))
          (shanks-tuple (cl-map 'vector #'shanks-coerce (shanks-tuple-elems v) (cdr ty)))
        v)))
   ((and (shanks-nat-p v) (eq (shanks-nat-type v) 'Array) (null (shanks-nat-targs v)))
    ;; An array literal whose element type is fixed by context.
    (let ((ty (shanks-expand-alias type)))
      (when (and (eq (car-safe ty) 'nom) (eq (nth 1 ty) 'Array) (nth 2 ty))
        (setf (shanks-nat-targs v) (nth 2 ty))
        (let ((elt (car (nth 2 ty)))
              (vec (car (shanks-nat-data v))))
          (dotimes (i (cdr (shanks-nat-data v)))
            (aset vec i (shanks-coerce (aref vec i) elt)))))
      v))
   (t v)))

(defun shanks-type-name (v)
  "The name of the run-time type of V, as a symbol."
  (cond ((eq v t) 'Bool)
        ((null v) 'Bool)
        ((consp v) (car v))
        ((integerp v) 'I64)
        ((floatp v) 'F64)
        ((shanks-str-p v) 'String)
        ((shanks-obj-p v) (shanks-entity-name (shanks-obj-entity v)))
        ((shanks-nat-p v) (shanks-nat-type v))
        ((shanks-tuple-p v) 'tuple)
        ((shanks-fn-p v) 'lambda)
        (t 'unknown)))

(defun shanks-describe (v)
  (cond ((shanks-tuple-p v) "a tuple")
        ((shanks-fn-p v) "a lambda")
        (t (symbol-name (shanks-type-name v)))))

(defun shanks-entity-provides-all (entity)
  "All type names ENTITY provides, transitively, including itself."
  (let ((result (list (shanks-entity-name entity)))
        (todo (shanks-entity-provides entity)))
    (while todo
      (let* ((ty (shanks-expand-alias (pop todo))))
        (shanks-case ty
          ((nom name _)
           (unless (memq name result)
             (push name result)
             (let ((e (shanks-find-entity name)))
               (when e (setq todo (append (shanks-entity-provides e) todo))))))
          ((isect . ts) (setq todo (append ts todo))))))
    result))

(defun shanks-has-method-p (v name)
  (cond ((shanks-obj-p v)
         (or (gethash name (shanks-entity-methods (shanks-obj-entity v)))
             (and (memq name '(ne le gt ge compare)) t)
             (and (eq name 'eq) (eq (shanks-entity-kind (shanks-obj-entity v)) 'primitive))))
        ((shanks-fn-p v) (eq name 'apply))
        (t (and (shanks-native-method (shanks-type-name v) name) t))))

(defun shanks--interface-method-names (entity)
  (let ((names nil))
    (maphash (lambda (k _m) (push k names)) (shanks-entity-methods entity))
    (dolist (p (shanks-entity-provides entity))
      (shanks-case (shanks-expand-alias p)
        ((nom n _)
         (let ((e (shanks-find-entity n)))
           (when e (setq names (append (shanks--interface-method-names e) names)))))))
    (delete-dups names)))

(defconst shanks-native-interfaces
  '((Stringable string) (Hashable hash) (Hashable64 hash64)
    (Equatable eq) (Comparable eq lt) (Iterator has_next next)
    (ReadSeq size apply values) (Seq size apply push values)
    (ReadElement apply) (Disposable dispose) (DisposableActor dispose)
    (ByteSeqIter values) (ReadSeqIter values)
    (Real string) (Number string) (Integer string) (Int string)
    (Signed string) (Unsigned string) (FloatingPoint string) (Float string))
  "Built-in interfaces, checked structurally by the methods listed.")

(defconst shanks-number-groups
  '((Int U8 U16 U32 U64 U128 ULong USize I8 I16 I32 I64 I128 ILong ISize)
    (Integer U8 U16 U32 U64 U128 ULong USize I8 I16 I32 I64 I128 ILong ISize)
    (Unsigned U8 U16 U32 U64 U128 ULong USize)
    (Signed I8 I16 I32 I64 I128 ILong ISize)
    (Float F32 F64) (FloatingPoint F32 F64)
    (Number U8 U16 U32 U64 U128 ULong USize I8 I16 I32 I64 I128 ILong ISize F32 F64)
    (Real U8 U16 U32 U64 U128 ULong USize I8 I16 I32 I64 I128 ILong ISize F32 F64)))

(defun shanks--container-elements-match (v args)
  "Does the built-in container V match the type arguments ARGS?"
  (let ((have (shanks-nat-targs v)))
    (if have
        (cl-every (lambda (h a) (or (null a) (shanks-subtype-p h a)))
                  have args)
      ;; No recorded type arguments: look at the elements.
      (shanks-case (shanks-nat-type v)
        ('Array (let ((vec (car (shanks-nat-data v))) (n (cdr (shanks-nat-data v))))
                  (cl-loop for i below n always (shanks-is-type (aref vec i) (car args)))))
        ('List (cl-every (lambda (x) (shanks-is-type x (car args))) (car (shanks-nat-data v))))
        (_ t)))))

(defun shanks-is-type (v type)
  "Non-nil if the value V is of the (resolved) TYPE."
  (setq type (shanks-expand-alias type))
  (shanks-case type
    ('nil t)
    ((nom name args)
     (cond
      ((eq name 'Any) t)
      ((eq name 'Bool) (or (eq v t) (null v)))
      ((eq name 'None) (eq v shanks-none))
      ((shanks-number-type-p name)
       (and (shanks-num-p v) (eq (shanks-num-type v) name)))
      ((assq name shanks-number-groups)
       (and (shanks-num-p v) (memq (shanks-num-type v) (cdr (assq name shanks-number-groups))) t))
      ((eq name 'String) (shanks-str-p v))
      ((eq name 'ByteSeq) (or (shanks-str-p v)
                              (and (shanks-nat-p v) (eq (shanks-nat-type v) 'Array))))
      ((shanks-obj-p v)
       (let ((e (shanks-find-entity name)))
         (cond ((and args (eq e (shanks-obj-entity v)))
                ;; Same generic class: its type arguments must agree.
                (let ((have (shanks-obj-targs v)))
                  (cl-every (lambda (p a)
                              (let ((h (cdr (assq (car p) have))))
                                (or (null h) (null a)
                                    (and (shanks-subtype-p h a) (shanks-subtype-p a h)))))
                            (shanks-entity-tparams e) args)))
               ((memq name (shanks-entity-provides-all (shanks-obj-entity v)))
                ;; A generic trait: compare how the class binds its parameters.
                (or (null args) (null e)
                    (let ((bound (shanks--provided-targs (shanks-obj-entity v) e
                                                         (shanks-obj-targs v))))
                      (or (null bound)
                          (cl-every (lambda (p a)
                                      (let ((h (cdr (assq (car p) bound))))
                                        (or (null h) (null a)
                                            (and (shanks-subtype-p h a) (shanks-subtype-p a h)))))
                                    (shanks-entity-tparams e) args)))))
               ((and e (eq (shanks-entity-kind e) 'interface))
                (cl-every (lambda (m) (shanks-has-method-p v m))
                          (shanks--interface-method-names e)))
               ((assq name shanks-native-interfaces)
                (cl-every (lambda (m) (shanks-has-method-p v m))
                          (cdr (assq name shanks-native-interfaces))))
               (t nil))))
      ((and (shanks-nat-p v) (eq (shanks-nat-type v) name) args)
       (shanks--container-elements-match v args))
      ((and (shanks-nat-p v) args (memq name '(ReadSeq Seq ReadElement))
            (memq (shanks-nat-type v) '(Array List)))
       (shanks--container-elements-match v args))
      ((shanks-nat-p v)
       (or (eq (shanks-nat-type v) name)
           (memq name (plist-get (gethash (shanks-nat-type v) shanks-native-types) :provides))
           (let ((iface (or (cdr (assq name shanks-native-interfaces))
                            (let ((e (shanks-find-entity name)))
                              (and e (memq (shanks-entity-kind e) '(interface))
                                   (shanks--interface-method-names e))))))
             (and iface (cl-every (lambda (m) (shanks-has-method-p v m)) iface)))))
      ((shanks-fn-p v)
       (let ((e (shanks-find-entity name)))
         (and e (eq (shanks-entity-kind e) 'interface)
              (equal (shanks--interface-method-names e) '(apply)))))
      ((or (shanks-num-p v) (shanks-str-p v) (memq v '(t nil)))
       (let ((iface (or (cdr (assq name shanks-native-interfaces))
                        (let ((e (shanks-find-entity name)))
                          (and e (eq (shanks-entity-kind e) 'interface)
                               (shanks--interface-method-names e))))))
         (and iface (cl-every (lambda (m) (shanks-has-method-p v m)) iface))))
      ;; Built-in interfaces are structural, for any kind of value.
      ((assq name shanks-native-interfaces)
       (and (cl-every (lambda (m) (shanks-has-method-p v m))
                      (cdr (assq name shanks-native-interfaces)))
            (or (null args) (not (shanks-nat-p v))
                (not (memq name '(ReadSeq Seq ReadElement)))
                (shanks--container-elements-match v args))))
      ;; An unbound type parameter: we cannot tell, so assume it matches.
      ((and (null args) (not (shanks-find-entity name))
            (not (gethash name shanks-native-types)))
       t)
      (t nil)))
    ((union . ts) (cl-some (lambda (ty) (shanks-is-type v ty)) ts))
    ((isect . ts) (cl-every (lambda (ty) (shanks-is-type v ty)) ts))
    ((ttuple . ts)
     (and (shanks-tuple-p v)
          (= (length ts) (length (shanks-tuple-elems v)))
          (cl-every #'shanks-is-type (shanks-tuple-elems v) ts)))
    ((arrow _ r) (shanks-is-type v r))
    ((lambdatype . _) (or (shanks-fn-p v) (shanks-has-method-p v 'apply)))
    (_ t)))

;;; Subtyping between types, for iftype guards

(defun shanks--type-method-names (type)
  "Method names available on values of the nominal TYPE, or :unknown."
  (shanks-case (shanks-expand-alias type)
    ((nom name _)
     (let ((e (shanks-find-entity name)))
       (cond (e (shanks--interface-method-names e))
             ((gethash name shanks-native-types)
              (let ((names nil)
                    (tables (list (plist-get (gethash name shanks-native-types) :methods))))
                (when (shanks-number-type-p name)
                  (push (plist-get (gethash (if (shanks-float-type-p name) :float :int)
                                            shanks-native-types)
                                   :methods)
                        tables))
                (dolist (tb tables) (maphash (lambda (k _v) (push k names)) tb))
                names))
             (t :unknown))))
    (_ :unknown)))

(defvar shanks--subtype-depth 0)

(defun shanks-subtype-p (sub super)
  "Non-nil if the type SUB is a subtype of SUPER (both resolved).
Reference capabilities are ignored."
  (let ((shanks--subtype-depth (1+ shanks--subtype-depth)))
    (cond ((equal sub super) t)
          ;; Recursive type aliases: assume the best once deep enough.
          ((> shanks--subtype-depth 40) t)
          (t (shanks--subtype-p sub super)))))

(defun shanks--subtype-p (sub super)
  (setq sub (shanks-expand-alias sub) super (shanks-expand-alias super))
  (shanks-case super
    ('nil t)
    ((cap _) t)
    ((arrow _ r) (shanks-subtype-p sub r))
    ((union . ts) (if (eq (car-safe sub) 'union)
                        (cl-every (lambda (s) (shanks-subtype-p s super)) (cdr sub))
                      (cl-some (lambda (ty) (shanks-subtype-p sub ty)) ts)))
    ((isect . ts) (cl-every (lambda (ty) (shanks-subtype-p sub ty)) ts))
    ((ttuple . ts) (and (eq (car-safe sub) 'ttuple)
                          (= (length ts) (length (cdr sub)))
                          (cl-every #'shanks-subtype-p (cdr sub) ts)))
    ((nom name _)
     (shanks-case sub
       ((union . ss) (cl-every (lambda (s) (shanks-subtype-p s super)) ss))
       ((isect . ss) (cl-some (lambda (s) (shanks-subtype-p s super)) ss))
       ((arrow _ r) (shanks-subtype-p r super))
       ((ttuple . _)
        ;; Tuples have no methods: only Any and empty interfaces hold them.
        (or (eq name 'Any)
            (let ((pe (shanks-find-entity name)))
              (and pe (eq (shanks-entity-kind pe) 'interface)
                   (null (shanks--interface-method-names pe))))))
       ((nom sname _)
        (let ((se (shanks-find-entity sname))
              (pe (shanks-find-entity name)))
          (cond
           ((eq name 'Any) t)
           ((eq sname name)
            ;; Generic types are invariant in their type arguments.
            (let ((sargs (nth 2 sub)) (pargs (nth 2 super)))
              (or (null sargs) (null pargs)
                  (and (= (length sargs) (length pargs))
                       (cl-every (lambda (a b) (and (shanks-subtype-p a b) (shanks-subtype-p b a)))
                                 sargs pargs)))))
           ((and (shanks-number-type-p sname) (assq name shanks-number-groups))
            (and (memq sname (cdr (assq name shanks-number-groups))) t))
           ((and se (memq name (shanks-entity-provides-all se))) t)
           ((or (and pe (eq (shanks-entity-kind pe) 'interface))
                (assq name shanks-native-interfaces))
            (let ((have (shanks--type-method-names sub))
                  (need (if pe (shanks--interface-method-names pe)
                          (cdr (assq name shanks-native-interfaces)))))
              (and (listp have) (cl-every (lambda (m) (memq m have)) need))))
           (t nil))))
       (_ nil)))
    (_ nil)))

(defun shanks-guard-holds (guard targs)
  "Evaluate an iftype GUARD with the type arguments TARGS."
  (shanks-case guard
    ((sub a b)
     (let ((ra (shanks-resolve-type a targs)))
       ;; An unbound type parameter cannot be shown to match.
       (and (not (and (eq (car-safe ra) 'nom)
                      (null (nth 2 ra))
                      (not (shanks-find-entity (nth 1 ra)))
                      (not (gethash (nth 1 ra) shanks-native-types))
                      (not (assq (nth 1 ra) shanks-native-aliases))))
            (shanks-subtype-p ra (shanks-resolve-type b targs)))))
    ((and x y) (and (shanks-guard-holds x targs) (shanks-guard-holds y targs)))
    ((or x y) (or (shanks-guard-holds x targs) (shanks-guard-holds y targs)))
    ((not x) (not (shanks-guard-holds x targs)))
    (_ nil)))

;;; Native method registry

(defun shanks-native-type (name)
  (or (gethash name shanks-native-types)
      (let ((plist (list :methods (make-hash-table :test 'eq)
                         :ctors (make-hash-table :test 'eq))))
        (puthash name plist shanks-native-types)
        plist)))

(defun shanks-native-method (type name)
  (let ((nt (gethash type shanks-native-types)))
    (or (and nt (gethash name (plist-get nt :methods)))
        ;; A type with a :dispatch function accepts any method, as a
        ;; proxy for an actor elsewhere does.
        (let ((dispatch (and nt (plist-get nt :dispatch))))
          (and dispatch
               (list (lambda (self &rest args) (funcall dispatch self name args)))))
        (let ((group (cond ((shanks-number-type-p type)
                            (if (shanks-float-type-p type) :float :int))
                           (t nil))))
          (and group
               (let ((gt (gethash group shanks-native-types)))
                 (and gt (gethash name (plist-get gt :methods)))))))))

;;; Native types in one form
;;
;; A native type is defined whole, in one form, the way a Pony class
;; is: its properties, then its constructors (new), methods (fun) and
;; aliases.  Types are closed, so defining a type again replaces it.
;;
;;   (shanks-deftype String
;;     "A mutable string of bytes."
;;     :is (shanks--seq)                 ; traits: shared methods
;;     (new create (&optional len) ...)  ; type-args, method-args bound
;;     (fun size () ...)                 ; self bound
;;     (alias iso_array array)
;;     (each (name op) ((add +) (sub -))  ; a family of members, made
;;       (fun name (y) (... 'op ...))))   ; when the form is read
;;
;; In every member, `this-type' is the name of the type it belongs to.
;; In `each', {VAR} in a symbol's name is replaced too: read_{size}.
;; The rows of `each' may be computed when the form is read, as
;; ,EXPRESSION.  A list of names defines several types alike.  Properties are those
;; of `shanks-native-types' (:primitive, :package, :fields, :fallback,
;; :dispatch, ...).  Shared methods are written once with
;; `shanks-deftrait' and named in :is.

;; How the members of a type indent, in Emacs Lisp mode.
(put 'fun 'lisp-indent-function 2)
(put 'new 'lisp-indent-function 2)
(put 'each 'lisp-indent-function 2)

(defun shanks--member-param-names (params)
  (mapcar (lambda (p) (if (consp p) (car p) p))
          (cl-remove '&optional params)))

(defun shanks--subst-symbols (alist form)
  "FORM with the symbols in ALIST replaced, as `each' does.  In other
symbols, {VAR} is replaced by VAR's value: read_{size} with size u8 is
read_u8."
  (cond ((and (symbolp form) (assq form alist)) (cdr (assq form alist)))
        ((and (symbolp form) form (string-match-p "{" (symbol-name form)))
         (intern (replace-regexp-in-string
                  "{\\([^}]+\\)}"
                  (lambda (m)
                    (let ((v (assq (intern (match-string 1 m)) alist)))
                      (if v (format "%s" (cdr v)) m)))
                  (symbol-name form) t t)))
        ((consp form) (cons (shanks--subst-symbols alist (car form))
                            (shanks--subst-symbols alist (cdr form))))
        (t form)))

(defun shanks--expand-members (members)
  "MEMBERS, a type's or trait's body, as forms that make (KIND NAME FN
PARAM-NAMES) entries, or (:alias NEW OLD)."
  (mapcan
   (lambda (m)
     (shanks-case m
       ((fun name params . body)
        (let ((doc (and (stringp (car body)) (cdr body) (list (pop body)))))
          `((list :methods ',name
                  (cl-function (lambda (self ,@params) ,@doc (ignore self) ,@body))
                  ',(shanks--member-param-names params)))))
       ((new name params . body)
        (let ((doc (and (stringp (car body)) (cdr body) (list (pop body)))))
          `((list :ctors ',name
                  (cl-function (lambda (type-args method-args ,@params)
                                 ,@doc (ignore type-args method-args) ,@body))
                  ',(shanks--member-param-names params)))))
       ((alias new old) `((list :alias ',new ',old)))
       ((each vars rows . templates)
        (shanks--expand-members
         (cl-loop for row in (if (eq (car-safe rows) '\,) (eval (cadr rows) t) rows)
                  append (let ((alist (cl-mapcar #'cons vars row)))
                           (mapcar (lambda (tm) (shanks--subst-symbols alist tm)) templates)))))
       (_ (error "Not a member of a native type: %S" m))))
   members))

(defun shanks--install-members (plist entries)
  (dolist (e entries)
    (shanks-case e
      ((:list :alias new old)
       (let ((found (or (gethash old (plist-get plist :methods))
                        (gethash old (plist-get plist :ctors)))))
         (unless found (error "Alias %s of a missing %s" new old))
         (puthash new found (plist-get plist (if (gethash old (plist-get plist :methods))
                                                  :methods :ctors)))))
      ((:list kind name fn names)
       (puthash name (cons fn names) (plist-get plist kind))))))

(defun shanks--split-deftype (spec)
  "SPEC as (DOC PROPERTIES MEMBERS)."
  (let ((doc (and (stringp (car spec)) (pop spec))) (props nil))
    (while (keywordp (car spec))
      (push (pop spec) props)
      (push (pop spec) props))
    (list doc (nreverse props) spec)))

(defmacro shanks-deftrait (name &rest spec)
  "Define methods shared by native types, which name NAME in :is."
  (declare (indent 1) (doc-string 2))
  (shanks-let (((_doc _props members) (shanks--split-deftype spec)))
    `(put ',name 'shanks-trait
          (lambda (this-type) (ignore this-type) (list ,@(shanks--expand-members members))))))

(defmacro shanks-deftype (names &rest spec)
  "Define the native type NAMES (a name or a list of them) whole.
SPEC is an optional docstring, properties, and members: (new NAME
PARAMS BODY...), (fun NAME PARAMS BODY...), (alias NEW OLD) and (each
VARS ROWS MEMBER...).  See the commentary above."
  (declare (indent 1) (doc-string 2))
  (shanks-let (((_doc props members) (shanks--split-deftype spec))
              (names (if (listp names) names (list names))))
    (let ((traits (plist-get props :is))
          (props (cl-loop for (k v) on props by #'cddr
                          unless (eq k :is) append (list k v))))
      `(progn
         (dolist (this-type ',names)
           (let ((plist (list :methods (make-hash-table :test 'eq)
                              :ctors (make-hash-table :test 'eq)
                              ,@props)))
             (dolist (trait ',traits)
               (shanks--install-members plist (funcall (get trait 'shanks-trait) this-type)))
             (shanks--install-members plist (list ,@(shanks--expand-members members)))
             (puthash this-type plist shanks-native-types)))
         ',names))))

(defun shanks--arrange-args (param-names args named)
  "Put positional ARGS and NAMED arguments in the order of PARAM-NAMES."
  (if (null named)
      args
    (let* ((n (max (length param-names) (length args)))
           (vec (make-vector n shanks-undefined)))
      (cl-loop for a in args for i from 0 do (aset vec i a))
      (dolist (nm named)
        (let ((pos (cl-position (car nm) param-names)))
          (unless pos (shanks-fail "no parameter named %s" (car nm)))
          (aset vec pos (cdr nm))))
      ;; Trailing undefined arguments mean "use the default".
      (let ((lst (append vec nil)))
        (while (and lst (eq (car (last lst)) shanks-undefined))
          (setq lst (butlast lst)))
        (mapcar (lambda (x) (if (eq x shanks-undefined) nil x)) lst)))))

;;; Which jumps a piece of code can make

(defvar shanks--jumps-cache (make-hash-table :test 'eq :weakness 'key))

(defun shanks--contains-p (node tags stop)
  "Non-nil if the AST NODE contains a node tagged with one of TAGS, not
looking inside nodes tagged with one of STOP.  Every cons is checked,
since nodes also hide in the tails of dotted pairs."
  (cond ((not (consp node)) nil)
        ((memq (car node) tags) t)
        ((memq (car node) stop) nil)
        (t (or (shanks--contains-p (car node) tags stop)
               (shanks--contains-p (cdr node) tags stop)))))

(defun shanks--may-return (body)
  "Non-nil if BODY can execute `return' (lambdas and objects have their own)."
  (let ((v (gethash body shanks--jumps-cache 'unknown)))
    (if (not (eq v 'unknown)) v
      (puthash body (shanks--contains-p body '(return) '(lambda object)) shanks--jumps-cache))))

(defun shanks--may-continue (node)
  "Non-nil if NODE can execute a `continue' that belongs to an enclosing loop.
A nested loop's body has its own, but a continue in its condition,
iterator or else clause belongs to the enclosing loop."
  (cond ((not (consp node)) nil)
        ((eq (car node) 'continue) t)
        ((memq (car node) '(lambda object)) nil)
        ((and (memq (car node) '(while repeat for)) (proper-list-p node))
         (shanks-case node
           ((while c _ e) (or (shanks--may-continue c) (shanks--may-continue e)))
           ((repeat _ c e) (or (shanks--may-continue c) (shanks--may-continue e)))
           ((for _ i _ e) (or (shanks--may-continue i) (shanks--may-continue e)))
           (_ t)))
        (t (or (shanks--may-continue (car node))
               (shanks--may-continue (cdr node))))))

;;; Evaluation

(defmacro shanks-defeval (tag args &rest body)
  "Define the evaluator for AST nodes tagged TAG.
ARGS is (NODE ENV EXPECT)."
  (declare (indent 2))
  `(put ',tag 'shanks-eval (lambda ,args ,@body)))

(defun shanks-eval (node env &optional expect)
  "Evaluate the AST NODE in ENV.  EXPECT is the type the context wants."
  (let ((fn (get (car node) 'shanks-eval)))
    (if fn
        (funcall fn node env expect)
      (shanks-fail "cannot evaluate %S" (car node)))))

(defun shanks-eval-typed (node env type)
  "Evaluate NODE expecting TYPE and coerce the result to it."
  (shanks-coerce (shanks-eval node env type) type))

(shanks-defeval seq (node env expect)
  (let ((result shanks-none) (rest (cdr node)))
    (while rest
      (setq result (shanks-eval (car rest) env (if (cdr rest) nil expect)))
      (setq rest (cdr rest)))
    result))

(shanks-defeval lit (node _env expect)
  (shanks-coerce (cadr node) expect))

(shanks-defeval str (node _env _expect)
  (shanks-string-literal (cadr node)))

(shanks-defeval this (_node env _expect)
  (shanks-env-this env))

(shanks-defeval dontcare (_node _env _expect)
  shanks-none)

(defvar shanks--default-arg-line nil
  "While evaluating a default argument, the line of the call: __loc there
means the caller's location.")

(shanks-defeval loc (node _env _expect)
  (let ((c shanks--current-method))
    (make-shanks-nat :type 'SourceLoc
                     :data (list (or shanks--default-arg-line (cadr node))
                                 (if (and (consp c) (shanks-method-p (cdr c)))
                                     (symbol-name (shanks-method-name (cdr c)))
                                   "")
                                 (if (and (consp c) (shanks-obj-p (car c)))
                                     (symbol-name (shanks-entity-name (shanks-obj-entity (car c))))
                                   "")
                                 (and (consp c) (shanks-method-p (cdr c))
                                      (shanks-entity-file (shanks-method-entity (cdr c))))))))

(defvar shanks--field-indexes (make-hash-table :test 'eq :weakness 'key)
  "Field positions for each entity: entity -> hash table name -> index.")

(defun shanks--entity-field-index (entity)
  (or (gethash entity shanks--field-indexes)
      (let ((h (make-hash-table :test 'eq)) (i 0))
        (dolist (f (shanks-entity-fields entity))
          (puthash (nth 1 f) i h)
          (setq i (1+ i)))
        (puthash entity h shanks--field-indexes))))

(defun shanks-new-fields (entity)
  "A fresh vector for ENTITY's fields, all unassigned."
  (make-vector (length (shanks-entity-fields entity)) shanks-undefined))

(defsubst shanks-obj-field (obj name &optional missing)
  "The value of OBJ's field NAME, or MISSING if it has no such field.
An unassigned field gives `shanks-undefined'."
  (let ((i (gethash name (shanks--entity-field-index (shanks-obj-entity obj)))))
    (if i (aref (shanks-obj-fields obj) i) missing)))

(defsubst shanks-obj-has-field (obj name)
  (and (gethash name (shanks--entity-field-index (shanks-obj-entity obj))) t))

(defun shanks-obj-put-field (obj name value)
  (aset (shanks-obj-fields obj)
        (gethash name (shanks--entity-field-index (shanks-obj-entity obj)))
        value))

(defun shanks-field-get (obj name)
  (let ((v (shanks-obj-field obj name shanks-undefined)))
    (when (eq v shanks-undefined)
      (shanks-fail "field %s of %s read before it was set"
                   name (shanks-describe obj)))
    v))

(defun shanks-entity-field-type (entity name)
  (let ((i (gethash name (shanks--entity-field-index entity))))
    (and i (nth 2 (nth i (shanks-entity-fields entity))))))

(shanks-defeval ref (node env _expect)
  (let* ((name (cadr node))
         (cell (shanks-env-cell env name)))
    (if cell
        (let ((v (car cell)))
          (if (eq v shanks-undefined)
              (shanks-fail "variable %s used before it was assigned" name)
            v))
      (let ((this (shanks-env-this env)))
        (if (and (shanks-obj-p this)
                 (shanks-obj-has-field this name))
            (shanks-field-get this name)
          (shanks-fail "unknown variable %s" name))))))

(shanks-defeval typeref (node env _expect)
  ;; A type used as a value means T.create().
  (shanks-call-type (shanks-resolve-type (cadr node) (shanks-env-targs env))
                    'create nil nil nil env))

(shanks-defeval dot (node env _expect)
  (shanks-let (((:case (dot recv-node name _targs)) node))
    (if (eq (car recv-node) 'typeref)
        ;; Type.method with no arguments, e.g. `None' or `Foo.bar'
        ;; written without parentheses: Pony needs (), but be kind.
        (shanks-call-type (shanks-resolve-type (cadr recv-node) (shanks-env-targs env))
                          name nil nil nil env)
      (shanks-get-field (shanks-eval recv-node env) name))))

(defun shanks-get-field (recv name)
  (catch 'shanks--field
    (shanks--get-field recv name)))

(defun shanks--get-field (recv name)
  (cond
   ((shanks-obj-p recv)
    (let ((v (shanks-obj-field recv name 'missing)))
      (cond ((eq v 'missing)
             (if (gethash name (shanks-entity-methods (shanks-obj-entity recv)))
                 (shanks-fail "method %s needs () to be called" name)
               (shanks-fail "%s has no field %s" (shanks-describe recv) name)))
            ((eq v shanks-undefined)
             (shanks-fail "field %s read before it was set" name))
            (t v))))
   ((shanks-tuple-p recv)
    (let ((s (symbol-name name)))
      (if (string-match "\\`_\\([0-9]+\\)\\'" s)
          (aref (shanks-tuple-elems recv) (1- (string-to-number (match-string 1 s))))
        (shanks-fail "tuples have no field %s" name))))
   ((shanks-nat-p recv)
    (let ((getter (plist-get (gethash (shanks-nat-type recv) shanks-native-types) :fields)))
      (or (let ((v (and getter (funcall getter recv name))))
            ;; A getter returns (:value . V) for a field whose value is false.
            (if (eq (car-safe v) :value) (throw 'shanks--field (cdr v)) v))
          (shanks-fail "%s has no field %s" (shanks-describe recv) name))))
   (t (shanks-fail "%s has no field %s" (shanks-describe recv) name))))

(shanks-defeval tuple (node env expect)
  (let* ((ty (and expect (shanks-expand-alias expect)))
         (types (and (eq (car-safe ty) 'ttuple) (cdr ty))))
    (shanks-tuple
     (vconcat (cl-loop for e in (cdr node)
                       for i from 0
                       collect (shanks-eval-typed e env (nth i types)))))))

(shanks-defeval array (node env expect)
  (let* ((type (if (cadr node)
                   (shanks-resolve-type (cadr node) (shanks-env-targs env))
                 (shanks--array-element-type expect)))
         (elems (mapcar (lambda (e) (shanks-eval-typed e env type)) (cddr node))))
    (unless type
      ;; Infer: give literals their defaults.
      (setq elems (mapcar #'shanks-finalize elems))
      (when elems
        (let ((name (shanks-type-name (car elems))))
          (when (and (not (memq name '(tuple lambda unknown)))
                     (cl-every (lambda (x) (eq (shanks-type-name x) name)) elems))
            (setq type (list 'nom name nil))))))
    (shanks-make-array (and type (list type)) (vconcat elems))))

(defun shanks--array-element-type (expect)
  "The element type an array literal gets from the type EXPECT, if any.
EXPECT may be Array[T], or a union or alias with one Array member."
  (let ((ex (and expect (shanks-expand-alias expect))))
    (shanks-case ex
      ((nom (:or 'Array 'ReadSeq 'Seq 'ReadElement 'Iterator) (:list elt)) elt)
      ((nom (:or 'ByteSeqIter 'ReadSeqIter) _)
       '(union (nom String nil) (nom Array ((nom U8 nil)))))
      (((union isect) . members)
       (let ((found (delq nil (mapcar #'shanks--array-element-type members))))
         (and (= (length found) 1) (car found))))
      ((arrow _ r) (shanks--array-element-type r))
      (_ nil))))

(defun shanks-make-array (targs vec)
  "Make a Pony Array with type arguments TARGS holding the vector VEC."
  (make-shanks-nat :type 'Array :targs targs :data (cons vec (length vec))))

;;; Operators

(defconst shanks--operator-methods
  '((+ . add) (- . sub) (* . mul) (/ . div) (% . rem) (%% . mod)
    (<< . shl) (>> . shr) (== . eq) (!= . ne) (< . lt) (<= . le)
    (> . gt) (>= . ge) (and . op_and) (or . op_or) (xor . op_xor)
    (+~ . add_unsafe) (-~ . sub_unsafe) (*~ . mul_unsafe) (/~ . div_unsafe)
    (%~ . rem_unsafe) (%%~ . mod_unsafe) (<<~ . shl_unsafe) (>>~ . shr_unsafe)
    (==~ . eq_unsafe) (!=~ . ne_unsafe) (<~ . lt_unsafe) (<=~ . le_unsafe)
    (>~ . gt_unsafe) (>=~ . ge_unsafe)
    (+? . add_partial) (-? . sub_partial) (*? . mul_partial)
    (/? . div_partial) (%? . rem_partial) (%%? . mod_partial)))

(defun shanks--compute-base-op (op)
  (let ((s (symbol-name op)))
    (if (and (> (length s) 1) (memq (aref s (1- (length s))) '(?~ ??)))
        (intern (substring s 0 -1))
      op)))

(defsubst shanks--base-op (op)
  "OP without its unsafe (~) or partial (?) suffix."
  (or (get op 'shanks-base-op)
      (put op 'shanks-base-op (shanks--compute-base-op op))))

(defun shanks--same-bits (x y)
  (if (or (floatp x) (floatp y)) (eql (float x) (float y)) (= x y)))

(defun shanks-identical (a b)
  "Pony's `is'."
  ;; Numbers are identical when their bits are: eql tells -0.0 from 0.0
  ;; and treats a NaN as identical to itself.
  (cond ((and (consp a) (consp b)) (and (eq (car a) (car b)) (shanks--same-bits (cdr a) (cdr b))))
        ((and (numberp a) (numberp b)) (shanks--same-bits a b))
        ((and (numberp a) (consp b)) (shanks--same-bits a (cdr b)))
        ((and (consp a) (numberp b)) (shanks--same-bits (cdr a) b))
        ((and (shanks-tuple-p a) (shanks-tuple-p b))
         (and (= (length (shanks-tuple-elems a)) (length (shanks-tuple-elems b)))
              (cl-every #'shanks-identical (shanks-tuple-elems a) (shanks-tuple-elems b))))
        (t (eq a b))))

(defsubst shanks--shift-amount (b bits)
  "The amount a shift by B moves a word of BITS bits (nil: a literal's)."
  (if (not bits)
      b
    (min (if (< b 0) (+ b (ash 1 bits)) b) (1- bits))))

(defun shanks-int-op (op type a b)
  "Apply the integer operator OP to A and B, both Lisp integers.
TYPE is the Pony type, or nil for untyped literals."
  (let* ((info (and type (shanks-number-type-info type)))
         (signed (if info (nth 1 info) t))
         (bits (if info (car info) nil))
         (partial (memq op '(+? -? *? /? %? %%?)))
         (base (shanks--base-op op))
         (r (shanks-case base
              ('+ (+ a b)) ('- (- a b)) ('* (* a b))
              ('/ (if (= b 0) (if partial (shanks-pony-error) 0) (truncate a b)))
              ('% (if (= b 0) (if partial (shanks-pony-error) 0) (% a b)))
              ('%% (if (= b 0) (if partial (shanks-pony-error) 0) (mod a b)))
              ;; As ponyc's gen_shl and gen_shr: the amount, taken as
              ;; unsigned, is clamped to the width less one, so I8(1) << 8
              ;; is -128.  (A constant amount that big doesn't compile.)
              ('<< (ash a (shanks--shift-amount b bits)))
              ('>> (ash a (- (shanks--shift-amount b bits))))
              ('and (logand a b)) ('or (logior a b)) ('xor (logxor a b))
              ('== (= a b)) ('!= (/= a b)) ('< (< a b)) ('<= (<= a b))
              ('> (> a b)) ('>= (>= a b))
              (_ (shanks-fail "bad integer operator %s" op)))))
    (cond ((memq base '(== != < <= > >=)) r)
          ((null type) r)
          ((and partial
                (let ((lo (if signed (- (ash 1 (1- bits))) 0))
                      (hi (if signed (1- (ash 1 (1- bits))) (1- (ash 1 bits)))))
                  (or (< r lo) (> r hi))))
           (shanks-pony-error))
          (t (shanks-num type r)))))

(defun shanks-float-op (op type a b)
  (let* ((a (float a)) (b (float b))
         (base (shanks--base-op op))
         (r (shanks-case base
              ('+ (+ a b)) ('- (- a b)) ('* (* a b))
              ('/ (cond ((/= b 0) (/ a b))
                        ((= a 0) 0.0e+NaN)
                        ((> a 0) 1.0e+INF)
                        (t -1.0e+INF)))
              ('% (if (= b 0) 0.0e+NaN (- a (* b (ftruncate (/ a b))))))
              ('%% (if (= b 0) 0.0e+NaN (- a (* b (ffloor (/ a b))))))
              ;; != as ponyc's gen_ne: LLVM's ordered not-equal, false
              ;; if either is NaN (Emacs's /= would say t).
              ('== (= a b)) ('!= (or (< a b) (> a b))) ('< (< a b)) ('<= (<= a b))
              ('> (> a b)) ('>= (>= a b))
              (_ (shanks-fail "bad float operator %s" op)))))
    (cond ((memq base '(== != < <= > >=)) r)
          ((null type) r)
          (t (shanks-num type r)))))

(defun shanks-number-binop (op a b)
  "Apply OP to Pony numbers A and B."
  (let* ((ta (and (consp a) (car a)))
         (tb (and (consp b) (car b)))
         (type (or ta tb))
         (x (shanks-num-val a))
         (y (shanks-num-val b)))
    (if (if type (shanks-float-type-p type) (or (floatp x) (floatp y)))
        (shanks-float-op op type x y)
      (when (or (floatp x) (floatp y))
        (setq x (truncate x) y (truncate y)))
      (shanks-int-op op type x y))))

(defun shanks-binop (op a b)
  "Apply the binary operator OP to the values A and B."
  (cond
   ((memq op '(is isnt))
    (let ((r (shanks-identical a b))) (if (eq op 'is) r (not r))))
   ((and (shanks-num-p a) (shanks-num-p b))
    (shanks-number-binop op a b))
   ((memq a '(t nil))
    (shanks-case (shanks--base-op op)
      ('== (eq a (and b t))) ('!= (not (eq a (and b t))))
      ('xor (not (eq a (and b t))))
      ('and (and a b t)) ('or (and (or a b) t))
      (_ (shanks-fail "Bool has no operator %s" op))))
   (t
    (let ((method (cdr (assq op shanks--operator-methods))))
      (unless method (shanks-fail "unknown operator %s" op))
      (shanks-call-with-values a method (list b) nil nil)))))

(shanks-defeval binop (node env expect)
  (catch 'shanks--spread
    (shanks--eval-binop node env expect)))

(defun shanks--eval-binop (node env expect)
  (shanks-let (((:case (binop op l r)) node))
    (cond
     ((memq op '(and or))
      ;; Short-circuit for Bool; bitwise for numbers.
      (let ((a (shanks-eval l env (and (not (memq op '(and or))) expect))))
        (cond ((eq a t) (if (eq op 'or) t (and (shanks-eval r env) t)))
              ((null a) (if (eq op 'and) nil (and (shanks-eval r env) t)))
              (t (let ((b (shanks-eval r env (if (consp a) (shanks-nom (car a)) expect))))
                   (when (and (numberp a) (consp b))
                     (setq a (shanks-num (car b) a)))
                   (when (and (numberp a) (numberp b) expect)
                     (setq a (shanks-coerce a expect) b (shanks-coerce b expect)))
                   (shanks-binop op a b))))))
     ((and (eq (car r) 'tuple) (not (memq op '(is isnt)))
           (let ((a (shanks-eval l env)))
             (and (not (shanks-num-p a)) (not (memq a '(t nil)))
                  (throw 'shanks--spread
                         (shanks-call-with-values
                          a (cdr (assq op shanks--operator-methods))
                          (mapcar (lambda (e) (shanks-eval e env)) (cdr r))
                          nil nil))))))
     (t
      (let* ((arith (not (memq (shanks--base-op op) '(== != < <= > >= is isnt))))
             (a (shanks-eval l env (and arith expect)))
             (b (shanks-eval r env (cond ((consp a) (shanks-nom (car a)))
                                         (arith expect)))))
        (when (and (numberp a) (consp b))
          (setq a (shanks-num (car b) a)))
        (when (and arith (numberp a) (numberp b) expect)
          (setq a (shanks-coerce a expect) b (shanks-coerce b expect)))
        (shanks-binop op a b))))))

(shanks-defeval unop (node env expect)
  (shanks-let (((:case (unop op e)) node))
    (let ((v (shanks-eval e env (and (memq op '(- -~ not)) expect))))
      (shanks-case op
        ((:or '- '-~)
         (cond ((consp v) (if (shanks-float-type-p (car v))
                              (cons (car v) (- (cdr v)))
                            (shanks-num (car v) (- (cdr v)))))
               ((numberp v) (- v))
               (t (shanks-call-method v 'neg nil nil))))
        ('not
         (cond ((eq v t) nil)
               ((null v) t)
               ((consp v) (shanks-num (car v) (lognot (cdr v))))
               ((numberp v) (lognot v))
               (t (shanks-call-method v 'op_not nil nil))))
        ((:or 'addressof 'digestof)
         (shanks-num (if (eq op 'digestof) 'U64 'USize) (shanks--digest v)))))))

(declare-function shanks--float-to-bits "shanks-builtin")

(defun shanks--digest (v)
  "A number identifying V as `is' does: by value for numbers and tuples,
as ponyc's digestof gives it (a number's bits, zero-extended; a 128-bit
one's halves xored; a tuple's elements xored)."
  (cond ((shanks-num-p v)
         (let ((type (shanks-num-type v)) (n (shanks-num-val v)))
           (pcase type
             ('F32 (shanks--float-to-bits n 8 23))
             ('F64 (shanks--float-to-bits n 11 52))
             (_ (let ((w (or (car (shanks-number-type-info type)) 64)))
                  (if (> w 64)
                      (let ((u (logand n (1- (ash 1 w)))))
                        (logxor (ash u -64) (logand u (1- (ash 1 64)))))
                    (logand n (1- (ash 1 w)))))))))
        ((memq v '(t nil)) (if v 1 0))
        ((shanks-tuple-p v)
         (apply #'logxor 0 (mapcar #'shanks--digest (shanks-tuple-elems v))))
        (t (abs (sxhash-eq v)))))

(shanks-defeval as (node env _expect)
  (let* ((type (shanks-resolve-type (nth 2 node) (shanks-env-targs env)))
         (v (shanks-eval (nth 1 node) env type)))
    (setq v (shanks-coerce v type))
    (if (shanks-is-type v type) v (shanks-pony-error))))

(shanks-defeval consume (node env expect)
  (shanks-eval (cadr node) env expect))

(shanks-defeval recover (node env expect)
  (shanks-eval (cadr node) env expect))

;;; Variables and assignment

(shanks-defeval let (node env _expect)
  ;; A declaration without an initial value: `var x: U32'.
  (shanks-env-define env (cadr node) shanks-undefined
                     (shanks-resolve-type (nth 2 node) (shanks-env-targs env)))
  shanks-none)
(put 'var 'shanks-eval (get 'let 'shanks-eval))

(defun shanks-assign (lhs value env)
  "Assign VALUE to LHS.  Return the old value, as Pony does."
  (shanks-case lhs
    (((let var) name type)
     (let ((rtype (shanks-resolve-type type (shanks-env-targs env))))
       (shanks-env-define env name
                          (if rtype (shanks-coerce value rtype) (shanks-finalize value))
                          rtype)
       shanks-none))
    ((ref name)
     (let ((cell (shanks-env-cell env name)))
       (if cell
           (prog1 (car cell)
             (setcar cell (if (cdr cell) (shanks-coerce value (cdr cell))
                            (shanks-finalize value))))
         (let ((this (shanks-env-this env)))
           (if (and (shanks-obj-p this)
                    (shanks-obj-has-field this name))
               (shanks-set-field this name value)
             (shanks-fail "assignment to unknown variable %s" name))))))
    ((dot recv name _)
     (let ((obj (shanks-eval recv env)))
       (unless (shanks-obj-p obj)
         (shanks-fail "cannot assign to field %s of %s" name (shanks-describe obj)))
       (shanks-set-field obj name value)))
    ((call f args named)
     ;; a(i) = v  is  a.update(i where value = v)
     (let ((recv (shanks-eval-callee-value f env)))
       (shanks-call-method recv 'update
                           (mapcar (lambda (a) (shanks-eval a env)) args)
                           (append (mapcar (lambda (n) (cons (car n) (shanks-eval (cdr n) env)))
                                           named)
                                   (list (cons 'value value))))))
    ((tuple . targets)
     (unless (and (shanks-tuple-p value)
                  (= (length targets) (length (shanks-tuple-elems value))))
       (shanks-fail "cannot destructure %s into %d names"
                    (shanks-describe value) (length targets)))
     (shanks-tuple
      (vconcat (cl-loop for target in targets
                        for v across (shanks-tuple-elems value)
                        collect (shanks-assign target v env)))))
    ((dontcare) shanks-none)
    (_ (shanks-fail "cannot assign to %S" (car lhs)))))

(defun shanks-set-field (obj name value)
  (let ((old (shanks-obj-field obj name 'missing)))
    (when (eq old 'missing)
      (shanks-fail "%s has no field %s" (shanks-describe obj) name))
    (let ((type (shanks-entity-field-type (shanks-obj-entity obj) name)))
      (shanks-obj-put-field obj name
                            (if type
                                (shanks-coerce value (shanks-resolve-type type (shanks-obj-targs obj)))
                              value)))
    old))

(defun shanks--lhs-type (lhs env)
  "The declared type of the assignment target LHS, if known."
  (shanks-case lhs
    (((let var) _ type) (shanks-resolve-type type (shanks-env-targs env)))
    ((ref name)
     (let ((cell (shanks-env-cell env name)))
       (if cell (cdr cell)
         (let ((this (shanks-env-this env)))
           (when (shanks-obj-p this)
             (let ((ty (shanks-entity-field-type (shanks-obj-entity this) name)))
               (and ty (shanks-resolve-type ty (shanks-obj-targs this)))))))))
    ((dot (this) name _)
     (let ((this (shanks-env-this env)))
       (when (shanks-obj-p this)
         (let ((ty (shanks-entity-field-type (shanks-obj-entity this) name)))
           (and ty (shanks-resolve-type ty (shanks-obj-targs this)))))))
    ((tuple . targets)
     (let ((types (mapcar (lambda (x) (shanks--lhs-type x env)) targets)))
       (and (cl-some #'identity types) (cons 'ttuple types))))
    (_ nil)))

(shanks-defeval assign (node env _expect)
  (shanks-let (((:case (assign lhs rhs)) node))
    (when (memq (car lhs) '(let var))
      ;; Declare first, so that `let x: T = x.create()' can find T.
      (shanks-env-define env (nth 1 lhs) shanks-undefined
                         (shanks-resolve-type (nth 2 lhs) (shanks-env-targs env))))
    (if (and (eq (car lhs) 'call) (not (shanks--pure-node-p (nth 1 lhs))))
        ;; a(i) = v: ponyc evaluates i, then v, then a.
        (shanks-let* (((:case (call f args named)) lhs)
                     (evald (shanks-eval-args args named env nil))
                     (value (shanks-eval rhs env))
                     (recv (shanks-eval-callee-value f env)))
          (shanks-call-with-values recv 'update (car evald)
                                   (append (cdr evald) (list (cons 'value value)))
                                   nil))
      (let ((value (shanks-eval rhs env (shanks--lhs-type lhs env))))
        (shanks-assign lhs value env)))))

;;; Control flow

(defsubst shanks-truthy (v _node)
  (cond ((eq v t) t)
        ((null v) nil)
        (t (shanks-fail "condition is %s, not Bool" (shanks-describe v)))))

(shanks-defeval if (node env expect)
  (let ((clauses (nth 1 node)) (result 'none-yet))
    (while (and clauses (eq result 'none-yet))
      (when (shanks-truthy (shanks-eval (caar clauses) env) node)
        (setq result (shanks-eval (cdar clauses) env expect)))
      (setq clauses (cdr clauses)))
    (if (eq result 'none-yet)
        (if (nth 2 node) (shanks-eval (nth 2 node) env expect) shanks-none)
      result)))

(defconst shanks-platform-flags
  '(linux posix unix x86 x86_64 lp64 native128 littleendian)
  "Flags true in `ifdef' conditions: we pretend to be 64-bit Linux.")

(defun shanks--eval-ifdef-cond (node)
  (shanks-case node
    ((ref name) (memq name shanks-platform-flags))
    ((str _) nil)
    ((lit v) v)
    ((unop 'not e) (not (shanks--eval-ifdef-cond e)))
    ((binop 'and a b) (and (shanks--eval-ifdef-cond a) (shanks--eval-ifdef-cond b)))
    ((binop 'or a b) (or (shanks--eval-ifdef-cond a) (shanks--eval-ifdef-cond b)))
    (_ nil)))

(shanks-defeval iftype (node env expect)
  (let ((targs (shanks-env-targs env)) (clauses (nth 1 node)) (result 'none-yet))
    (while (and clauses (eq result 'none-yet))
      (when (shanks-guard-holds (caar clauses) targs)
        (setq result (shanks-eval (cdar clauses) env expect)))
      (setq clauses (cdr clauses)))
    (if (eq result 'none-yet)
        (if (nth 2 node) (shanks-eval (nth 2 node) env expect) shanks-none)
      result)))

(shanks-defeval ifdef (node env expect)
  (shanks-let (((:case (ifdef cond then else)) node))
    (if (shanks--eval-ifdef-cond cond)
        (shanks-eval then env expect)
      (if else (shanks-eval else env expect) shanks-none))))

(defconst shanks--no-value (make-symbol "no-value")
  "Thrown by `break' with no value: the loop's else clause gives the value.")

(defun shanks--loop-else (else env expect)
  (if else (shanks-eval else env expect) shanks-none))

(defmacro shanks--catch-continue (&rest body)
  "Run BODY; return t if it finished, nil if it hit `continue'."
  `(let ((finished nil))
     (catch 'shanks-continue ,@body (setq finished t))
     finished))

(defun shanks--run-while (test step env else expect)
  "Run a while loop as ponyc does.
TEST returns the condition; STEP runs one iteration and returns its value.
`continue' goes back to the test, and a false test after a `continue' (or
at the start) or a `break' with no value gives the else clause's value."
  (let ((result
         (catch 'shanks-break
           (let ((phase 'test) (value nil))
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
    (if (eq result shanks--no-value) (shanks--loop-else else env expect) result)))

(shanks-defeval while (node env expect)
  (shanks-let (((:case (while cond body else)) node))
    (shanks--run-while (lambda () (shanks-eval cond env))
                       (lambda () (shanks-eval body env expect))
                       env else expect)))

(shanks-defeval repeat (node env expect)
  ;; `continue' goes to the condition: true then gives the else clause.
  (shanks-let (((:case (repeat body cond else)) node))
    (let ((result
           (catch 'shanks-break
             (let ((phase 'body) (value nil))
               (while t
                 (unless (shanks--catch-continue
                          (if (eq phase 'body)
                              (progn
                                (setq value (shanks-eval body env expect))
                                (when (shanks-truthy (shanks-eval cond env) node)
                                  (throw 'shanks-break value)))
                            (if (shanks-truthy (shanks-eval cond env) node)
                                (throw 'shanks-break shanks--no-value)
                              (setq phase 'body))))
                   (setq phase 'cond)))))))
      (if (eq result shanks--no-value) (shanks--loop-else else env expect) result))))

(defun shanks-bind-pattern (pattern value env)
  "Bind the for-loop PATTERN (a name or nested list) to VALUE."
  (if (symbolp pattern)
      (unless (eq pattern '_)
        (shanks-env-define env pattern value))
    (unless (and (shanks-tuple-p value)
                 (= (length pattern) (length (shanks-tuple-elems value))))
      (shanks-fail "cannot destructure %s in for loop" (shanks-describe value)))
    (cl-loop for p in pattern for v across (shanks-tuple-elems value)
             do (shanks-bind-pattern p v env))))

(defun shanks-iterator-of (v)
  "Return V as an iterator: V itself, or V.values() for collections."
  (if (shanks-has-method-p v 'has_next)
      v
    (if (shanks-has-method-p v 'values)
        (shanks-call-method v 'values nil nil)
      (shanks-fail "%s is not an iterator" (shanks-describe v)))))

(defun shanks--iterator-functions (iter)
  "Closures (HAS-NEXT . NEXT) for ITER, fast for native iterators."
  (cond
   ((and (shanks-nat-p iter) (eq (shanks-nat-type iter) 'Iterator))
    (shanks-nat-data iter))
   ((and (shanks-nat-p iter) (memq (shanks-nat-type iter) '(Range Reverse)))
    (let* ((data (shanks-nat-data iter)) (has-next (nth 0 data)) (next (nth 1 data)))
      (cons has-next (lambda () (funcall next has-next)))))
   (t
    (cons (lambda () (shanks-call-method iter 'has_next nil nil))
          (lambda () (shanks-call-method iter 'next nil nil))))))

(shanks-defeval for (node env expect)
  ;; ponyc desugars this to a while loop over has_next(), in which an
  ;; error from next() is a `break' with no value.
  (shanks-let (((:case (for pattern iter-node body else)) node))
    (let* ((fns (if (eq (car iter-node) 'tuple)
                    ;; for (a, b) in (xs, ys): step several iterators together.
                    (let ((all (mapcar (lambda (n) (shanks--iterator-functions
                                                    (shanks-iterator-of (shanks-eval n env))))
                                       (cdr iter-node))))
                      (cons (lambda () (cl-every (lambda (f) (shanks-truthy (funcall (car f)) nil)) all))
                            (lambda () (shanks-tuple (vconcat (mapcar (lambda (f) (funcall (cdr f))) all))))))
                  (shanks--iterator-functions
                   (shanks-iterator-of (shanks-eval iter-node env)))))
           (has-next (car fns)) (next (cdr fns)))
      (shanks--run-while
       (lambda () (and (funcall has-next) t))
       (lambda ()
         (let ((v (catch 'shanks-error (cons 'ok (funcall next)))))
           (unless (eq (car-safe v) 'ok)
             (throw 'shanks-break shanks--no-value))
           (shanks-bind-pattern pattern (cdr v) env))
         (shanks-eval body env expect))
       env else expect))))

(shanks-defeval break (node env _expect)
  (throw 'shanks-break (if (cadr node) (shanks-eval (cadr node) env) shanks--no-value)))

(shanks-defeval continue (_node _env _expect)
  (throw 'shanks-continue shanks-none))

(shanks-defeval return (node env _expect)
  (throw 'shanks-return
         (if (cadr node)
             (let ((ret (car (shanks-env-cell env '%return))))
               (shanks-eval-typed (cadr node) env ret))
           shanks-none)))

(shanks-defeval error (_node _env _expect)
  (shanks-pony-error))

(shanks-defeval try (node env expect)
  (shanks-let (((:case (try body else then)) node))
    (let ((run (lambda ()
                 (let* ((ok nil)
                        (v (catch 'shanks-error
                             (prog1 (shanks-eval body env expect) (setq ok t)))))
                   (if ok v
                     (if else (shanks-eval else env expect) shanks-none))))))
      (if then
          (unwind-protect (funcall run) (shanks-eval then env))
        (funcall run)))))

(shanks-defeval with (node env expect)
  (shanks-let (((:case (with bindings body)) node))
    (let ((values (mapcar (lambda (b)
                            (let ((v (shanks-eval (cdr b) env)))
                              (shanks-bind-pattern (car b) v env)
                              v))
                          bindings)))
      (unwind-protect (shanks-eval body env expect)
        (dolist (v values)
          (when (shanks-has-method-p v 'dispose)
            (shanks-call-method v 'dispose nil nil)))))))

;;; Match

(defun shanks--same-kind-p (a b)
  "Non-nil if A and B have the same run-time type, for value patterns."
  (cond ((and (shanks-num-p a) (shanks-num-p b))
         (or (numberp a) (numberp b) (eq (car a) (car b))))
        ((and (shanks-obj-p a) (shanks-obj-p b))
         (eq (shanks-obj-entity a) (shanks-obj-entity b)))
        (t (eq (shanks-type-name a) (shanks-type-name b)))))

(defun shanks--pattern-shape-matches (pattern subject env)
  "Check PATTERN's tuple structure and capture types against SUBJECT,
without evaluating any value in it."
  (shanks-case pattern
    ((tuple . pats)
     (and (shanks-tuple-p subject)
          (= (length pats) (length (shanks-tuple-elems subject)))
          (cl-every (lambda (p v) (shanks--pattern-shape-matches p v env))
                    pats (append (shanks-tuple-elems subject) nil))))
    (((let var) _ type)
     (let ((rtype (shanks-resolve-type type (shanks-env-targs env))))
       (or (null rtype) (shanks-is-type (shanks-coerce subject rtype) rtype))))
    (_ t)))

(defun shanks-match-pattern (pattern subject env)
  "Non-nil if SUBJECT matches PATTERN; binds captures in ENV."
  (shanks-case pattern
    ((dontcare) t)
    (((let var) name type)
     (let ((rtype (shanks-resolve-type type (shanks-env-targs env))))
       (when (or (null rtype) (shanks-is-type (shanks-coerce subject rtype) rtype))
         (unless (eq name '_)
           (shanks-env-define env name (if rtype (shanks-coerce subject rtype) subject) rtype))
         t)))
    ((tuple . pats)
     ;; Elements are matched left to right.  (ponyc sometimes rules a
     ;; tuple out from its static type before evaluating any value in the
     ;; pattern; without static types we cannot.)
     (and (shanks-tuple-p subject)
          (= (length pats) (length (shanks-tuple-elems subject)))
          (cl-every (lambda (p v) (shanks-match-pattern p v env))
                    pats (append (shanks-tuple-elems subject) nil))))
    (_
     (let ((value (shanks-eval pattern env
                               (and (consp subject) (shanks-nom (car subject))))))
       (cond
        ((and (shanks-num-p value) (shanks-num-p subject))
         (and (shanks--same-kind-p value subject)
              (= (shanks-num-val value) (shanks-num-val subject))))
        ((not (shanks--same-kind-p value subject)) nil)
        ((memq value '(t nil)) (eq value subject))
        ((shanks-has-method-p value 'eq)
         (shanks-call-method value 'eq (list subject) nil))
        (t (shanks-identical value subject)))))))

(shanks-defeval match (node env expect)
  (shanks-let (((:case (match subject-node cases else)) node))
    (let ((subject (shanks-eval subject-node env))
          (result 'none-yet))
      (while (and cases (eq result 'none-yet))
        (shanks-let (((pattern guard body) (car cases)))
          (when (and (shanks-match-pattern pattern subject env)
                     (or (null guard) (shanks-truthy (shanks-eval guard env) node)))
            (setq result (shanks-eval body env expect))))
        (setq cases (cdr cases)))
      (if (eq result 'none-yet)
          (if else (shanks-eval else env expect) shanks-none)
        result))))

;;; Lambdas and object literals

(shanks-defeval lambda (node env _expect)
  (shanks-let (((:case (lambda params captures ret body)) node))
    (let ((cenv (shanks-env-flatten env))
          (targs (shanks-env-targs env))
          (package shanks--current-package)
          (file shanks--current-file))
      ;; Captures are evaluated in order, each able to see those before
      ;; it; `_' is evaluated for its effects only.
      (let ((capenv (shanks-env-new env)))
        (dolist (c captures)
          (shanks-let (((name type init) c))
            (let* ((rtype (shanks-resolve-type type targs))
                   (value (shanks-coerce (if init (shanks-eval init capenv rtype)
                                           (shanks-eval (list 'ref name) env))
                                         rtype)))
              (unless (eq name '_)
                (shanks-env-define capenv name value rtype)))))
        (dolist (entry (caar capenv))
          (shanks-env-define cenv (car entry) (cadr entry) (cddr entry))))
      (make-shanks-fn
       :name "lambda"
       :params params
       :function
       (lambda (args named)
         (let* ((shanks--current-package package)
                (shanks--current-file file)
                (fenv (shanks-env-new cenv))
                (rret (shanks-resolve-type ret targs)))
           (shanks-bind-params params
                               (if named (shanks--arrange-args-full params args named) args)
                               fenv targs)
           (shanks-env-define fenv '%return rret)
           (shanks-coerce (catch 'shanks-return (shanks-eval body fenv rret)) rret)))))))

(shanks-defeval object (node env _expect)
  (let ((entity (cadr node)))
    (shanks-link-entity entity)
    (let* ((captured (let ((c (shanks-env-flatten env)))
                       ;; The literal's own fields hide outer names.
                       (setcar (car c)
                               (cl-remove-if (lambda (entry)
                                               (cl-find (car entry) (shanks-entity-fields entity)
                                                        :key #'cadr))
                                             (caar c)))
                       c))
           (outer (shanks-env-this env))
           (obj (make-shanks-obj :entity entity
                                 :fields (shanks-new-fields entity)
                                 :targs (shanks-env-targs env)
                                 :env captured)))
      ;; The literal can use the enclosing object's fields by name.
      (when (shanks-obj-p outer)
        (dolist (f (shanks-entity-fields (shanks-obj-entity outer)))
          (let ((k (nth 1 f)))
            (unless (shanks-env-cell captured k)
              (shanks-env-define captured k (shanks-obj-field outer k))))))
      ;; Field initialisers see copies of the captured variables.  In an
      ;; actor literal they run in its constructor, where `this' is the
      ;; new actor; in a class literal `this' is the enclosing object.
      (let ((init-env (shanks-env-new (shanks-env-flatten env))))
        (when (cl-some (lambda (m) (eq (shanks-method-kind m) 'be))
                       (shanks-entity-method-list entity))
          (shanks-env-define init-env 'this obj))
        (shanks-init-fields obj init-env))
      obj)))

(shanks-defeval ffi (node env _expect)
  (shanks-ffi-call (nth 1 node) (mapcar (lambda (a) (shanks-finalize (shanks-eval a env)))
                                        (nth 2 node))))

(defun shanks--c-string-arg (v)
  "The text of a C string argument: a String or a Pointer to one."
  (cond ((shanks-str-p v) (shanks-string-text v))
        ((and (shanks-nat-p v) (eq (shanks-nat-type v) 'Pointer)
              (shanks-str-p (shanks-nat-data v)))
         (shanks-string-text (shanks-nat-data v)))
        (t (format "%s" v))))

(defun shanks--c-format (fmt args)
  "Format ARGS with the C printf format FMT, as C's printf would."
  (let ((text (shanks--c-string-arg fmt))
        (out nil) (pos 0))
    (while (string-match "%\\([-+ #0]*\\)\\([0-9]+\\|\\*\\)?\\(?:\\.\\([0-9]+\\|\\*\\)\\)?\\(?:hh\\|h\\|ll\\|l\\|z\\|j\\|t\\|L\\)?\\([diuxXocsfeEgG%]\\)"
                         text pos)
      (push (substring text pos (match-beginning 0)) out)
      (setq pos (match-end 0))
      (let* ((flags (match-string 1 text))
             (width (match-string 2 text))
             (prec (match-string 3 text))
             (conv (string-to-char (match-string 4 text))))
        (when (equal width "*") (setq width (number-to-string (shanks-int-value (pop args)))))
        (when (equal prec "*") (setq prec (number-to-string (shanks-int-value (pop args)))))
        (push
         (if (eq conv ?%) "%"
           (let* ((arg (pop args))
                  (conv (shanks-case conv (?i ?d) (?u ?d) (_ conv)))
                  (value (cond ((memq conv '(?s)) (shanks--c-string-arg arg))
                               ((memq conv '(?f ?e ?E ?g ?G)) (float (shanks-num-val arg)))
                               (t (shanks-int-value arg)))))
             (format (concat "%" flags (or width "") (if prec (concat "." prec) "")
                             (string conv))
                     value)))
         out)))
    (push (substring text pos) out)
    (apply #'concat (nreverse out))))

(defvar shanks-ffi-functions (make-hash-table :test 'equal)
  "Map from the name of a C function to a Lisp function that stands in
for it, called with the Pony arguments.  Other files add to it.")

(defun shanks-ffi-call (name args)
  "Run the C function NAME, for the few that make sense here."
  (shanks-case name
    (_ :if (gethash name shanks-ffi-functions)
     (apply (gethash name shanks-ffi-functions) args))
    ((:or "printf" "pony_os_std_print")
     (let ((s (shanks--c-format (car args) (cdr args))))
       (shanks-output 'out s)
       (shanks-num 'I32 (length s))))
    ("fprintf"
     (let ((s (shanks--c-format (cadr args) (cddr args))))
       (shanks-output (if (eq (car args) 'stdout) 'out 'err) s)
       (shanks-num 'I32 (length s))))
    ("puts" (shanks-output 'out (concat (shanks--c-string-arg (car args)) "\n"))
            (shanks-num 'I32 0))
    ("putchar" (shanks-output 'out (string (shanks-int-value (car args))))
               (car args))
    ((:or "snprintf" "_snprintf")
     ;; Writes into a String through the Pointer from its cstring().
     (let* ((dst (car args))
            (size (shanks-int-value (cadr args)))
            (text (encode-coding-string (shanks--c-format (nth 2 args) (nthcdr 3 args)) 'utf-8))
            (str (and (shanks-nat-p dst) (shanks-nat-data dst))))
       (when (shanks-str-p str)
         (setf (shanks-str-data str)
               (substring text 0 (max 0 (min (length text) (1- size))))))
       (shanks-num 'I32 (length text))))
    ("strtod"
     (let ((text (shanks--c-string-arg (car args))))
       (cons 'F64 (if (string-match "\\`[ \t\n]*\\([-+]?\\(?:[0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\(?:[eE][-+]?[0-9]+\\)?\\)" text)
                      (float (string-to-number (match-string 1 text)))
                    0.0))))
    ("pony_os_stdout" 'stdout)
    ("pony_os_stderr" 'stderr)
    ("pony_exitcode" (setq shanks-exit-code (shanks-int-value (car args))) shanks-none)
    ("exit" (throw 'shanks-exit (shanks-int-value (car args))))
    ("pony_get_exitcode" (shanks-num 'I32 shanks-exit-code))
    ("pony_schedulers" (shanks-num 'U32 1))
    ("pony_active_schedulers" (shanks-num 'U32 1))
    ("getpid" (shanks-num 'I32 (emacs-pid)))
    ((:or "ponyint_cpu_tick" "ponyint_cpu_tick_u64")
     (shanks-num 'U64 (truncate (* 1e9 (float-time)))))
    ((:or "ponyint_assert_disable_popups" "pony_triggergc" "pony_ctx" "pony_register_thread" "pony_unregister_thread")
     shanks-none)
    (_ (shanks-fail "the C function @%s is not available in this interpreter" name))))

;;; Calls

(defun shanks-bind-params (params args env targs &optional types)
  "Bind PARAMS to ARGS in ENV, evaluating defaults as needed.
TYPES, if given, are the parameters' already resolved types."
  (let ((rest args))
    (dolist (p params)
      (shanks-let (((name type default) p))
        (let ((rtype (if types (pop types) (shanks-resolve-type type targs)))
              (arg (if rest (pop rest) shanks-undefined)))
          (when (eq arg shanks-undefined)
            (if default
                (setq arg (let ((shanks--default-arg-line shanks--line))
                            (shanks-eval default env rtype)))
              (shanks-fail "missing argument %s" name)))
          (let ((frame (car env)))
            (setcar frame (cons (cons name (cons (shanks-coerce arg rtype) rtype))
                                (car frame)))))))
    (when rest
      (shanks-fail "too many arguments"))))

(defun shanks--method-description (recv method)
  (format "%s.%s" (if (shanks-obj-p recv)
                      (shanks-entity-name (shanks-obj-entity recv))
                    (shanks-describe recv))
          (shanks-method-name method)))

(defun shanks-invoke (recv method args named &optional method-targs param-types)
  "Run the user METHOD with receiver RECV, synchronously.
PARAM-TYPES, if given, are the resolved types of its parameters."
  (let* ((env (shanks-env-new (and (shanks-obj-p recv) (shanks-obj-env recv))))
         (targs (shanks--bind-tparams (shanks-method-tparams method) method-targs
                                      (shanks--receiver-targs recv method)))
         (ret (and (not (eq (shanks-method-kind method) 'new))
                   (shanks-resolve-type (shanks-method-ret method) targs)))
         (shanks--current-method (cons recv method))
         (shanks--call-stack (cons shanks--current-method shanks--call-stack))
         (shanks--current-package (shanks-entity-package (shanks-method-entity method)))
         (shanks--current-file (shanks-entity-file (shanks-method-entity method))))
    (setcar (car env) (list (cons 'this (cons recv nil))
                            (cons '%targs (cons targs nil))
                            (cons '%return (cons ret nil))))
    (shanks-bind-params (shanks-method-params method)
                        (if named
                            (shanks--arrange-args-full (shanks-method-params method) args named)
                          args)
                        env targs param-types)
    (let ((body (shanks-method-body method)))
      (unless body
        (shanks-fail "method %s has no body" (shanks-method-name method)))
      (let ((result (if (shanks--may-return body)
                        (catch 'shanks-return (shanks-eval body env ret))
                      (shanks-eval body env ret))))
        (if (eq (shanks-method-kind method) 'new)
            recv
          (shanks-coerce result ret))))))

(defun shanks--receiver-targs (recv method)
  "Type arguments in scope for METHOD running on RECV.
A method inherited from a generic trait sees the trait's type
parameters bound as the receiver's class provides them."
  (let ((own (and (shanks-obj-p recv) (shanks-obj-targs recv)))
        (from (shanks-method-entity method)))
    (if (or (not (shanks-obj-p recv)) (null from)
            (eq from (shanks-obj-entity recv))
            (null (shanks-entity-tparams from)))
        own
      (append (shanks--provided-targs (shanks-obj-entity recv) from own) own))))

(defun shanks--provided-targs (entity trait targs)
  "How ENTITY binds TRAIT's type parameters, searching its provides."
  (let ((seen nil) (result nil) (todo (mapcar (lambda (p) (cons p targs))
                                              (shanks-entity-provides entity))))
    (while (and todo (not result))
      (shanks-let* (((ty . env) (pop todo))
                   (ty (shanks-expand-alias ty)))
        (shanks-case ty
          ((nom name args)
           (let ((e (shanks-find-entity name)))
             (when (and e (not (memq e seen)))
               (push e seen)
               (let ((bound (cl-mapcar (lambda (p a) (cons (car p) (shanks-resolve-type a env)))
                                       (shanks-entity-tparams e) args)))
                 (if (eq e trait)
                     (setq result bound)
                   (dolist (p (shanks-entity-provides e))
                     (push (cons p (append bound env)) todo)))))))
          ((isect . ts) (dolist (x ts) (push (cons x env) todo))))))
    result))

(defun shanks--bind-tparams (tparams targs outer)
  "Pair TPARAMS with TARGS, using defaults for missing ones, before OUTER."
  (let ((result outer))
    (dolist (p tparams)
      (let ((a (if targs (pop targs)
                 (and (nth 2 p) (shanks-resolve-type (nth 2 p) result)))))
        (when a (push (cons (car p) a) result))))
    result))

(defun shanks--arrange-args-full (params args named)
  "Like `shanks--arrange-args' but leaving gaps for defaults."
  (let* ((names (mapcar #'car params))
         (vec (make-vector (max (length names) (length args)) shanks-undefined)))
    (cl-loop for a in args for i from 0 do (aset vec i a))
    (dolist (nm named)
      (let ((pos (cl-position (car nm) names)))
        (unless pos (shanks-fail "no parameter named %s" (car nm)))
        (aset vec pos (cdr nm))))
    (let ((lst (append vec nil)))
      (while (and lst (eq (car (last lst)) shanks-undefined))
        (setq lst (butlast lst)))
      lst)))

(defun shanks-find-method (entity name &optional targs method-targs)
  "Find method NAME of ENTITY, choosing the first specialisation whose
iftype guard holds for the receiver's type arguments TARGS and the
call's METHOD-TARGS."
  (shanks-link-entity entity)
  (or (and (shanks-entity-specialisations entity)
           (cl-find-if (lambda (m)
                         (and (eq (shanks-method-name m) name)
                              (shanks-guard-holds
                               (shanks-method-guarded m)
                               (shanks--bind-tparams (shanks-method-tparams m) method-targs
                                                     targs))))
                       (shanks-entity-specialisations entity)))
      (let ((m (gethash name (shanks-entity-methods entity))))
        (if (and m (shanks-method-guarded m) (shanks-entity-specialisations entity))
            ;; The default is a specialisation whose guard failed: look
            ;; for an unguarded definition.
            (or (cl-find-if (lambda (x) (and (eq (shanks-method-name x) name)
                                             (not (shanks-method-guarded x))))
                            (shanks-entity-method-list entity))
                m)
          m))))

(defun shanks-call-method (recv name args named &optional targs)
  "Call method NAME on RECV with the evaluated ARGS and NAMED arguments."
  (cond
   ((shanks-obj-p recv)
    (let* ((entity (shanks-obj-entity recv))
           (method (shanks-find-method entity name (shanks-obj-targs recv) targs)))
      (cond
       ((and method (eq (shanks-method-kind method) 'be))
        (shanks-send recv method args named)
        shanks-none)
       ((and method (eq (shanks-method-kind method) 'new))
        ;; obj.create(...) makes a new object of obj's type.
        (shanks-construct entity name args named (shanks-obj-targs recv) targs))
       (method (shanks-invoke recv method args named targs))
       (t (shanks-default-method recv name args)))))
   ((shanks-fn-p recv)
    (if (eq name 'apply)
        (funcall (shanks-fn-function recv) args named)
      (shanks-fail "a lambda has no method %s" name)))
   (t
    (let* ((type (shanks-type-name recv))
           (m (shanks-native-method type name)))
      (cond
       (m
        (let ((shanks--native-targs targs))
          (apply (car m) recv (shanks--arrange-args (cdr m) args named))))
       ;; x.create(...) on a built-in value makes a new one of its type.
       ((gethash name (plist-get (gethash type shanks-native-types) :ctors))
        (shanks-native-construct type name args named
                                 (and (shanks-nat-p recv) (shanks-nat-targs recv)) targs))
       (t
        (shanks-fail "%s has no method %s" (shanks-describe recv) name)))))))

(defun shanks-default-method (recv name args)
  "Methods that Pony types get without writing them."
  (let ((entity (shanks-obj-entity recv)))
    (shanks-case name
      ('eq (if (eq (shanks-entity-kind entity) 'primitive)
               (eq recv (car args))
             (shanks-fail "%s has no method eq" (shanks-describe recv))))
      ('ne (not (shanks-call-method recv 'eq args nil)))
      ('le (or (shanks-call-method recv 'lt args nil)
               (shanks-call-method recv 'eq args nil)))
      ('gt (not (shanks-call-method recv 'le args nil)))
      ('ge (not (shanks-call-method recv 'lt args nil)))
      ('compare (cond ((shanks-call-method recv 'eq args nil) (shanks-native-primitive 'Equal))
                      ((shanks-call-method recv 'lt args nil) (shanks-native-primitive 'Less))
                      (t (shanks-native-primitive 'Greater))))
      ('string (if (eq (shanks-entity-kind entity) 'primitive)
                   (shanks-string (symbol-name (shanks-entity-name entity)))
                 (shanks-fail "%s has no method string" (shanks-describe recv))))
      (_ (shanks-fail "%s has no method %s" (shanks-describe recv) name)))))

(defun shanks-native-primitive (name)
  (or (gethash name shanks--primitive-instances)
      (puthash name (make-shanks-nat :type name) shanks--primitive-instances)))

(defun shanks-method-param-types (method recv targs)
  "The resolved parameter types of METHOD called on RECV with TARGS.
Cached on the method when they do not depend on type arguments."
  (if (and (null targs) (null (shanks-obj-targs recv))
           (null (shanks-method-tparams method)))
      (or (shanks-method-cache method)
          (setf (shanks-method-cache method)
                (cons 'types (mapcar (lambda (p) (shanks-resolve-type (nth 1 p) nil))
                                     (shanks-method-params method)))))
    (cons 'types
          (let ((env-targs (append (cl-mapcar (lambda (p a) (cons (car p) a))
                                              (shanks-method-tparams method) targs)
                                   (shanks-obj-targs recv))))
            (mapcar (lambda (p) (shanks-resolve-type (nth 1 p) env-targs))
                    (shanks-method-params method))))))

(defun shanks-param-types (recv name targs)
  "The resolved parameter types of method NAME on RECV, for literals."
  (when (shanks-obj-p recv)
    (let ((m (shanks-find-method (shanks-obj-entity recv) name)))
      (when m
        (let ((env-targs (append (cl-mapcar (lambda (p a) (cons (car p) a))
                                            (shanks-method-tparams m) targs)
                                 (shanks-obj-targs recv))))
          (mapcar (lambda (p) (shanks-resolve-type (nth 1 p) env-targs))
                  (shanks-method-params m)))))))

(defun shanks--native-param-types (recv)
  "For built-in generic containers, the type to give literal arguments."
  (when (shanks-nat-p recv)
    (car (shanks-nat-targs recv))))

(defun shanks-eval-args (arg-nodes named-nodes env param-types &optional default-type
                                    param-names)
  "Evaluate ARG-NODES and NAMED-NODES.  Return (ARGS . NAMED)."
  (cons (cl-loop for a in arg-nodes
                 for i from 0
                 collect (let ((ty (or (nth i param-types) default-type)))
                           (shanks-coerce (shanks-eval a env ty) ty)))
        (mapcar (lambda (n)
                  (let* ((pos (cl-position (car n) param-names))
                         (ty (or (and pos (nth pos param-types)) default-type)))
                    (cons (car n) (shanks-coerce (shanks-eval (cdr n) env ty) ty))))
                named-nodes)))

(defun shanks-eval-callee-value (f env)
  "Evaluate F, the thing being called in F(args), as a value."
  (shanks-case f
    ((ref name)
     (if (or (shanks-env-cell env name)
             (let ((this (shanks-env-this env)))
               (and (shanks-obj-p this)
                    (shanks-obj-has-field this name))))
         (shanks-eval f env)
       (shanks-fail "unknown variable %s" name)))
    (_ (shanks-eval f env))))

(defun shanks--method-param-names (recv name)
  (when (shanks-obj-p recv)
    (let ((m (shanks-find-method (shanks-obj-entity recv) name)))
      (and m (mapcar #'car (shanks-method-params m))))))

(defun shanks--callable-field (recv name)
  "If NAME is a field of RECV rather than a method, return its value."
  (cond ((shanks-obj-p recv)
         (let ((v (shanks-obj-field recv name 'missing)))
           (and (not (eq v 'missing)) (not (eq v shanks-undefined))
                (not (shanks-find-method (shanks-obj-entity recv) name))
                (list v))))
        ((shanks-nat-p recv)
         (and (not (shanks-native-method (shanks-nat-type recv) name))
              (let ((getter (plist-get (gethash (shanks-nat-type recv) shanks-native-types)
                                       :fields)))
                (and getter (let ((v (funcall getter recv name)))
                              (cond ((eq (car-safe v) :value) (list (cdr v)))
                                    (v (list v))))))))))

(defun shanks-call-on-value (recv name arg-nodes named-nodes targs env)
  (let ((field (shanks--callable-field recv name)))
    (if field
        (shanks-call-on-value (car field) 'apply arg-nodes named-nodes nil env)
      (shanks--call-on-value recv name arg-nodes named-nodes targs env))))

(defun shanks--call-on-value (recv name arg-nodes named-nodes targs env)
  (let ((method (and (shanks-obj-p recv)
                     (shanks-find-method (shanks-obj-entity recv) name (shanks-obj-targs recv) targs))))
    (if method
        ;; The common case: a method of a user-defined type.
        (let* ((types (cdr (shanks-method-param-types method recv targs)))
               (evald (shanks-eval-args arg-nodes named-nodes env types nil
                                        (and named-nodes
                                             (mapcar #'car (shanks-method-params method))))))
          (shanks-case (shanks-method-kind method)
            ('be (shanks-send recv method (car evald) (cdr evald)) shanks-none)
            ('new (shanks-construct (shanks-obj-entity recv) name (car evald) (cdr evald)
                                    (shanks-obj-targs recv) targs))
            (_ (shanks-invoke recv method (car evald) (cdr evald) targs
                              (and (null (cdr evald)) types)))))
      (shanks--call-on-value-slow recv name arg-nodes named-nodes targs env))))

(defun shanks--call-on-value-slow (recv name arg-nodes named-nodes targs env)
  (let* ((types (shanks-param-types recv name targs))
         (default (and (null types) (shanks--native-param-types recv)))
         (evald (shanks-eval-args arg-nodes named-nodes env types default
                                  (shanks--method-param-names recv name))))
    (shanks-call-method recv name (car evald) (cdr evald) targs)))

(shanks-defeval call (node env expect)
  (let ((shanks--line (or (gethash node shanks-node-lines) shanks--line)))
    (shanks--eval-call node env expect)))

(defun shanks--eval-call (node env _expect)
  (shanks-let (((:case (call f args named)) node))
    (shanks-case f
      ((dot (typeref type) name targs)
       (shanks-call-type-nodes (shanks-resolve-type type (shanks-env-targs env))
                               name args named targs env))
      ((dot recv-node name targs)
       (let ((ctor-type (shanks--constructor-through-variable recv-node name env)))
         (if ctor-type
             ;; x.create() where x is a not-yet-assigned field or
             ;; variable: construct a new value of x's declared type.
             (shanks-call-type-nodes ctor-type name args named targs env)
           (let ((rtargs (mapcar (lambda (ty) (shanks-resolve-type ty (shanks-env-targs env))) targs)))
             (if (shanks--pure-node-p recv-node)
                 (shanks-call-on-value (shanks-eval recv-node env) name args named rtargs env)
               ;; ponyc evaluates the arguments, in the order written, and
               ;; then the receiver.
               (let* ((evald (shanks-eval-args args named env nil))
                      (recv (shanks-eval recv-node env)))
                 (shanks-call-with-values recv name (car evald) (cdr evald) rtargs)))))))
      ((typeref type)
       (shanks-call-type-nodes (shanks-resolve-type type (shanks-env-targs env))
                               'create args named nil env t))
      ((ref name)
       (if (or (shanks-env-cell env name)
               (let ((this (shanks-env-this env)))
                 (and (shanks-obj-p this)
                      (shanks-obj-has-field this name))))
           ;; x(args) is x.apply(args)
           (shanks-call-on-value (shanks-eval f env) 'apply args named nil env)
         (let ((this (shanks-env-this env)))
           (unless this (shanks-fail "unknown function %s" name))
           (shanks-call-on-value this name args named nil env))))
      (_
       (shanks-call-on-value (shanks-eval f env) 'apply args named nil env)))))

(defun shanks--constructor-through-variable (recv-node name env)
  "If RECV-NODE names an unassigned variable or field, return its type.
Only when NAME could be a constructor."
  (let ((holder
         (shanks-case recv-node
           ((ref var)
            (let ((cell (shanks-env-cell env var)))
              (if cell
                  (and (eq (car cell) shanks-undefined) (list (cdr cell)))
                (let ((this (shanks-env-this env)))
                  (and (shanks-obj-p this)
                       (eq (shanks-obj-field this var 'missing) shanks-undefined)
                       (list (shanks-resolve-type
                              (shanks-entity-field-type (shanks-obj-entity this) var)
                              (shanks-obj-targs this))))))))
           ((dot (this) var _)
            (let ((this (shanks-env-this env)))
              (and (shanks-obj-p this)
                   (eq (shanks-obj-field this var 'missing) shanks-undefined)
                   (list (shanks-resolve-type
                          (shanks-entity-field-type (shanks-obj-entity this) var)
                          (shanks-obj-targs this)))))))))
    (and holder (car holder)
         (progn (ignore name) (car holder)))))

(defun shanks--pure-node-p (node)
  "Non-nil if evaluating NODE has no side effects worth ordering."
  (shanks-case node
    (((ref this lit str dontcare) . _) t)
    ((dot inner _ _) (shanks--pure-node-p inner))
    (_ nil)))

(defun shanks-call-with-values (recv name args named targs)
  "Call method NAME on RECV with already evaluated ARGS, giving any
number literals among them the parameters' types."
  (let ((field (shanks--callable-field recv name)))
    (if field
        (shanks-call-method (car field) 'apply args named)
      (let* ((method (and (shanks-obj-p recv)
                          (shanks-find-method (shanks-obj-entity recv) name (shanks-obj-targs recv) targs)))
             (types (if method (cdr (shanks-method-param-types method recv targs))
                      (let ((d (shanks--native-param-types recv)))
                        (and d (make-list (length args) d)))))
             (names (and method (mapcar #'car (shanks-method-params method))))
             (args (cl-loop for a in args for i from 0
                            collect (shanks-coerce a (nth i types))))
             (named (mapcar (lambda (n)
                              (let ((pos (cl-position (car n) names)))
                                (cons (car n) (shanks-coerce (cdr n) (and pos (nth pos types))))))
                            named)))
        (shanks-call-method recv name args named targs)))))

(shanks-defeval chain (node env _expect)
  (shanks-let (((:case (chain recv-node name targs args named)) node))
    (let ((rtargs (mapcar (lambda (ty) (shanks-resolve-type ty (shanks-env-targs env))) targs)))
      (if (shanks--pure-node-p recv-node)
          (let ((recv (shanks-eval recv-node env)))
            (shanks-call-on-value recv name args named rtargs env)
            recv)
        (let* ((evald (shanks-eval-args args named env nil))
               (recv (shanks-eval recv-node env)))
          (shanks-call-with-values recv name (car evald) (cdr evald) rtargs)
          recv)))))

(shanks-defeval papp (node env _expect)
  ;; recv~name(args): a lambda that calls name with these arguments
  ;; and any more given when it is applied.
  (shanks-let (((:case (papp recv-node name _targs args named)) node))
    (let* ((bound (mapcar (lambda (a) (shanks-eval a env)) args))
           (bound-named (mapcar (lambda (n) (cons (car n) (shanks-eval (cdr n) env))) named)))
      (if (eq (car recv-node) 'typeref)
          ;; Type~method: e.g. a constructor, called when applied.
          (let ((type (shanks-resolve-type (cadr recv-node) (shanks-env-targs env))))
            (make-shanks-fn
             :name (format "%s~%s" (nth 1 type) name)
             :function (lambda (more more-named)
                         (shanks-call-type type name (append bound more)
                                           (append bound-named more-named) nil nil))))
        (let ((recv (shanks-eval recv-node env)))
          (make-shanks-fn
           :name (format "%s~%s" (shanks-describe recv) name)
           :function (lambda (more more-named)
                       (shanks-call-method recv name (append bound more)
                                           (append bound-named more-named)))))))))

;;; Types as values: constructors and type-level calls

(defun shanks-lookup-type (type)
  "Return (KIND . THING) for the resolved nominal TYPE."
  (setq type (shanks-expand-alias type))
  (shanks-case type
    ((nom name _)
     (let ((e (shanks-find-entity name)))
       (cond (e (cons 'entity e))
             ((gethash name shanks-native-types) (cons 'native name))
             (t (shanks-fail "unknown type %s%s" name
                             (if shanks--missing-packages
                                 (format " (perhaps from %s, which was not found: set PONYPATH to the `packages' directory of ponyc)"
                                         (mapconcat (lambda (p) (format "\"%s\"" p))
                                                    shanks--missing-packages ", "))
                               ""))))))
    (_ (shanks-fail "cannot use the type %S as a value" type))))

(defun shanks--entity-targs (entity type)
  "Pair ENTITY's type parameters with the arguments in TYPE."
  (let ((args (nth 2 type)) (result nil))
    (dolist (p (shanks-entity-tparams entity))
      (let ((a (or (pop args) (nth 2 p))))
        (when a (push (cons (car p) a) result))))
    (nreverse result)))

(defun shanks-call-type-nodes (type name arg-nodes named-nodes targs env &optional sugar)
  "Evaluate TYPE.NAME(ARG-NODES).  SUGAR means it was written TYPE(...)."
  (let ((found (shanks-lookup-type type))
        (type (shanks-expand-alias type))
        (rtargs (mapcar (lambda (ty) (shanks-resolve-type ty (shanks-env-targs env))) targs)))
    (shanks-case found
      ((entity . entity)
       (shanks-link-entity entity)
       (let* ((etargs (shanks--entity-targs entity type))
              (ctor (gethash name (shanks-entity-methods entity)))
              (ctor (and ctor (eq (shanks-method-kind ctor) 'new) ctor)))
         (cond
          ;; As in ponyc: Foo(args) is Foo.create(args), unless create
          ;; takes no parameters, when it is Foo.create().apply(args).
          ((and sugar
                (let ((c (gethash 'create (shanks-entity-methods entity))))
                  (or (null c) (null (shanks-method-params c))))
                (shanks-find-method entity 'apply))
           (let ((obj (shanks-construct entity 'create nil nil etargs)))
             ;; Type arguments given to a non-generic type belong to apply.
             (shanks-call-on-value obj 'apply arg-nodes named-nodes
                                   (and (null (shanks-entity-tparams entity)) (nth 2 type))
                                   env)))
          ((or ctor (and (eq name 'create) (shanks--no-constructors-p entity)))
           (let* ((params (and ctor (shanks-method-params ctor)))
                  (ptargs (append (cl-mapcar (lambda (p a) (cons (car p) a))
                                             (and ctor (shanks-method-tparams ctor)) rtargs)
                                  etargs))
                  (types (mapcar (lambda (p) (shanks-resolve-type (nth 1 p) ptargs)) params))
                  (evald (shanks-eval-args arg-nodes named-nodes env types nil
                                           (mapcar #'car params))))
             (shanks-construct entity name (car evald) (cdr evald) etargs rtargs)))
          (t
           ;; Foo.method(): construct with create(), then call -- unless
           ;; the method is bare (fun @name), which needs no receiver.
           (let ((obj (if (let ((m (gethash name (shanks-entity-methods entity))))
                            (and m (shanks-method-bare m)))
                          (make-shanks-obj :entity entity :fields (shanks-new-fields entity)
                                           :targs etargs)
                        (shanks-construct entity 'create nil nil etargs))))
             (shanks-call-on-value obj name arg-nodes named-nodes rtargs env))))))
      ((native . tname)
       (let* ((ntargs (nth 2 type))
              (ctor (gethash name (plist-get (gethash tname shanks-native-types) :ctors))))
         (cond
          ((and sugar
                (or (not ctor) (null (cdr ctor)))
                (shanks-native-method tname 'apply))
           (shanks-call-on-value (shanks-native-construct tname 'create nil nil ntargs)
                                 'apply arg-nodes named-nodes nil env))
          ((or ctor (eq name 'create))
           (let ((evald (shanks-eval-args arg-nodes named-nodes env
                                          (shanks--native-ctor-types tname name ntargs rtargs)
                                          nil (cdr ctor))))
             (shanks-native-construct tname name (car evald) (cdr evald) ntargs rtargs)))
          (t
           (let ((obj (shanks-native-construct tname 'create nil nil ntargs)))
             (shanks-call-on-value obj name arg-nodes named-nodes rtargs env)))))))))

(defun shanks--native-ctor-types (tname name ntargs rtargs)
  "Types for literal arguments to native constructors."
  (cond
   ((shanks-number-type-p tname)
    (if (and (eq name 'from) rtargs) (list (car rtargs))
      (list (list 'nom tname nil))))
   ((memq tname '(Range Reverse))
    (let ((ty (or (car ntargs) '(nom USize nil))))
      (list ty ty ty)))
   ((and (eq tname 'Array) (eq name 'init))
    (list (car ntargs) '(nom USize nil)))
   (t nil)))

(defun shanks-call-type (type name args named targs env)
  "Like `shanks-call-type-nodes' but with evaluated ARGS."
  (ignore env)
  (shanks-case (shanks-lookup-type type)
    ((entity . entity)
     (let ((etargs (shanks--entity-targs entity (shanks-expand-alias type)))
           (ctor (gethash name (shanks-entity-methods (progn (shanks-link-entity entity) entity)))))
       (cond
        ((or (and ctor (eq (shanks-method-kind ctor) 'new))
             (and (eq name 'create) (shanks--no-constructors-p entity)))
         (shanks-construct entity name args named etargs targs))
        ((and (null ctor) (null args) (cl-find name (shanks-entity-fields entity) :key #'cadr))
         ;; Foo.x reads field x of Foo.create().
         (shanks-get-field (shanks-construct entity 'create nil nil etargs) name))
        (t (shanks-call-method (shanks-construct entity 'create nil nil etargs)
                               name args named targs)))))
    ((native . tname)
     (let ((ctor (gethash name (plist-get (gethash tname shanks-native-types) :ctors))))
       (if (or ctor (eq name 'create))
           (shanks-native-construct tname name args named (nth 2 (shanks-expand-alias type)) targs)
         (shanks-call-method (shanks-native-construct tname 'create nil nil
                                                      (nth 2 (shanks-expand-alias type)))
                             name args named targs))))))

(defun shanks-native-construct (tname name args named ntargs &optional rtargs)
  (let ((ctor (gethash name (plist-get (gethash tname shanks-native-types) :ctors))))
    (cond
     (ctor (apply (car ctor) ntargs rtargs
                  (shanks--arrange-args (cdr ctor) args named)))
     ((plist-get (gethash tname shanks-native-types) :primitive)
      (shanks-native-primitive tname))
     (t (shanks-fail "%s has no constructor %s" tname name)))))

(defun shanks--no-constructors-p (entity)
  (not (cl-some (lambda (m) (eq (shanks-method-kind m) 'new))
                (shanks-entity-method-list entity))))

(defun shanks-init-fields (obj &optional outer-env)
  "Set OBJ's fields to their initial values, if any have initialisers."
  (when (or outer-env (shanks--has-initialisers (shanks-obj-entity obj)))
    (shanks--init-fields obj outer-env)))

(defvar shanks--initialisers (make-hash-table :test 'eq :weakness 'key))

(defun shanks--has-initialisers (entity)
  (let ((v (gethash entity shanks--initialisers 'unknown)))
    (if (not (eq v 'unknown)) v
      (puthash entity (and (cl-some (lambda (f) (nth 3 f)) (shanks-entity-fields entity)) t)
               shanks--initialisers))))

(defun shanks--init-fields (obj &optional outer-env)
  "Set OBJ's fields to their initial values.
For an object literal, OUTER-ENV is the scope it appears in: its
field initialisers are evaluated there, so `this' is the outer object."
  (let* ((entity (shanks-obj-entity obj))
         (shanks--current-package (shanks-entity-package entity))
         (shanks--current-file (shanks-entity-file entity))
         (env (shanks-env-new (or outer-env (shanks-obj-env obj)))))
    (unless outer-env
      (shanks-env-define env 'this obj)
      (shanks-env-define env '%targs (shanks-obj-targs obj)))
    (let ((i 0))
      (dolist (f (shanks-entity-fields entity))
        (when (nth 3 f)
          (let* ((ty (shanks-resolve-type (nth 2 f) (shanks-obj-targs obj)))
                 (v (shanks-eval-typed (nth 3 f) env ty)))
            (aset (shanks-obj-fields obj) i v)
            ;; In an object literal, later initialisers see this field by
            ;; name, in place of any outer variable it shadows...
            (when outer-env (shanks-env-define env (nth 1 f) v ty))))
        ;; ...and may assign to it, so copy the names back to the fields.
        (when outer-env
          (let ((j 0))
            (dolist (g (shanks-entity-fields entity))
              (when (<= j i)
                (let ((cell (assq (nth 1 g) (caar env))))
                  (when cell (aset (shanks-obj-fields obj) j (cadr cell)))))
              (setq j (1+ j)))))
        (setq i (1+ i))))))

(defun shanks-construct (entity name args named etargs &optional method-targs)
  "Make a new instance of ENTITY using its constructor NAME."
  (shanks-link-entity entity)
  (shanks-case (shanks-entity-kind entity)
    ('primitive
     ;; One instance per primitive and set of type arguments.
     (let ((obj (or (gethash (cons entity etargs) shanks--generic-primitives)
                    (puthash (cons entity etargs)
                             (make-shanks-obj :entity entity :fields (shanks-new-fields entity)
                                              :targs etargs)
                             shanks--generic-primitives)))
           (ctor (gethash name (shanks-entity-methods entity))))
       ;; The instance is shared, but its constructor runs at every call.
       (when (and ctor (eq (shanks-method-kind ctor) 'new) (shanks-method-body ctor))
         (shanks-invoke obj ctor args named))
       obj))
    ((:or 'trait 'interface)
     (shanks-fail "cannot create an instance of %s %s"
                  (shanks-entity-kind entity) (shanks-entity-name entity)))
    (kind
     (let ((obj (make-shanks-obj :entity entity
                                 :fields (shanks-new-fields entity)
                                 :targs etargs))
           (ctor (gethash name (shanks-entity-methods entity))))
       (if (eq kind 'actor)
           (progn
             ;; Fields exist from the start, but an actor's constructor
             ;; runs asynchronously, as its first message.
             (let ((thunk (lambda ()
                            (shanks-init-fields obj)
                            (when ctor (shanks-invoke obj ctor args named method-targs)))))
               (when shanks-debug--active (shanks-debug--note-actor obj))
               (shanks-enqueue (if (and shanks-debug--active ctor)
                                   (shanks-debug--wrap-message thunk obj ctor args)
                                 thunk))))
         ;; Default arguments are evaluated before the field initialisers.
         (let ((full (and ctor (shanks--complete-args obj ctor args named method-targs))))
           (shanks-init-fields obj)
           (when ctor (shanks-invoke obj ctor full nil method-targs))))
       obj))))

(defun shanks--complete-args (recv method args named method-targs)
  "ARGS and NAMED for METHOD, with omitted parameters given their defaults."
  (let* ((params (shanks-method-params method))
         (given (if named (shanks--arrange-args-full params args named) args)))
    (if (and (>= (length given) (length params)) (not (memq shanks-undefined given)))
        given
      (let* ((env (shanks-env-new nil))
             (targs (shanks--bind-tparams (shanks-method-tparams method) method-targs
                                          (shanks-obj-targs recv)))
             (shanks--current-package (shanks-entity-package (shanks-method-entity method)))
             (shanks--current-file (shanks-entity-file (shanks-method-entity method))))
        (shanks-env-define env 'this recv)
        (shanks-env-define env '%targs targs)
        (cl-loop for p in params
                 for i from 0
                 collect (let ((a (if (< i (length given)) (nth i given) shanks-undefined)))
                           (if (and (eq a shanks-undefined) (nth 2 p))
                               (let ((shanks--default-arg-line shanks--line))
                                 (shanks-eval (nth 2 p) env (shanks-resolve-type (nth 1 p) targs)))
                             a)))))))

;;; Linking: give classes the default methods of their traits

(defun shanks--canonical-params (params)
  (mapcar (lambda (p) (list (nth 0 p) (shanks-canonical-type (nth 1 p)) (nth 2 p))) params))

(defun shanks--canonical-tparams (tparams)
  (mapcar (lambda (p) (list (nth 0 p) (shanks-canonical-type (nth 1 p))
                            (shanks-canonical-type (nth 2 p))))
          tparams))

(defun shanks--canonicalise-signatures (entity)
  "Resolve the type names in ENTITY's fields and method signatures in its
own package, so that they mean the same wherever they are used."
  (setf (shanks-entity-provides entity)
        (mapcar #'shanks-canonical-type (shanks-entity-provides entity)))
  (setf (shanks-entity-fields entity)
        (mapcar (lambda (f) (list (nth 0 f) (nth 1 f) (shanks-canonical-type (nth 2 f)) (nth 3 f)))
                (shanks-entity-fields entity)))
  (setf (shanks-entity-tparams entity) (shanks--canonical-tparams (shanks-entity-tparams entity)))
  (dolist (m (append (shanks-entity-method-list entity) (shanks-entity-specialisations entity)))
    (setf (shanks-method-params m) (shanks--canonical-params (shanks-method-params m)))
    (setf (shanks-method-ret m) (shanks-canonical-type (shanks-method-ret m)))
    (setf (shanks-method-tparams m) (shanks--canonical-tparams (shanks-method-tparams m)))))

(defun shanks-link-entity (entity)
  (unless (shanks-entity-linked entity)
    (setf (shanks-entity-linked entity) t)
    (let ((shanks--current-package (shanks-entity-package entity))
          (shanks--current-file (shanks-entity-file entity))
          (table (shanks-entity-methods entity)))
      (shanks--canonicalise-signatures entity)
      (dolist (p (shanks-entity-provides entity))
        (shanks-case (shanks-expand-alias p)
          ((nom name _)
           (let ((trait (shanks-find-entity name)))
             (when trait
               (shanks-link-entity trait)
               (dolist (m (shanks-entity-specialisations trait))
                 (unless (cl-find (shanks-method-name m) (shanks-entity-method-list entity)
                                  :key #'shanks-method-name)
                   (setf (shanks-entity-specialisations entity)
                         (append (shanks-entity-specialisations entity) (list m)))))
               (maphash (lambda (mname m)
                          (let ((own (gethash mname table)))
                            (when (or (null own)
                                      (and (null (shanks-method-body own))
                                           (shanks-method-body m)))
                              (puthash mname m table))))
                        (shanks-entity-methods trait)))))))
      ;; A class with no constructor gets `new create()'.
      (when (and (memq (shanks-entity-kind entity) '(class actor primitive struct))
                 (shanks--no-constructors-p entity)
                 (not (gethash 'create table)))
        (puthash 'create (make-shanks-method :kind 'new :name 'create
                                             :body '(seq) :entity entity)
                 table)))))

;;; Actors

(defvar shanks--queue-head nil)
(defvar shanks--queue-tail nil)

(defun shanks-enqueue (thunk)
  (let ((cell (list thunk)))
    (if shanks--queue-tail
        (setcdr shanks--queue-tail cell)
      (setq shanks--queue-head cell))
    (setq shanks--queue-tail cell)))

(defun shanks-send (actor method args named)
  "Send the behaviour METHOD to ACTOR.
Default arguments are evaluated now, by the sender, as in ponyc."
  (let* ((full (shanks--complete-args actor method args named nil))
         (thunk (lambda () (shanks-invoke actor method full nil))))
    (shanks-enqueue (if shanks-debug--active
                        (shanks-debug--wrap-message thunk actor method full)
                      thunk))))

(defvar shanks-messages-processed 0)
(defvar shanks-idle-hooks nil
  "Functions to run when no messages are waiting, such as timers.
Each returns non-nil if it queued more work.")

(defun shanks-run-scheduler ()
  "Process messages until there are none left."
  (while (or shanks--queue-head
             (run-hook-with-args-until-success 'shanks-idle-hooks))
    (while shanks--queue-head
      (let ((thunk (car shanks--queue-head)))
        (setq shanks--queue-head (cdr shanks--queue-head))
        (unless shanks--queue-head (setq shanks--queue-tail nil))
        (cl-incf shanks-messages-processed)
        (let ((ok nil))
          (catch 'shanks-error
            (catch 'shanks-return
              (funcall thunk))
            (setq ok t))
          (unless ok
            (shanks-fail "an error was raised in a behaviour and not handled")))))))

;;; Output

(defvar shanks-output-function nil
  "Function called with (STREAM BYTES) to write output.
STREAM is `out' or `err'; BYTES is a unibyte string.")

(defun shanks-output (stream text)
  "Write TEXT, a Lisp string, to STREAM."
  (funcall shanks-output-function stream
           (if (multibyte-string-p text) (encode-coding-string text 'utf-8) text)))

(provide 'shanks-runtime)

;;; shanks-runtime.el ends here
