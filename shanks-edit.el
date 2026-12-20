;;; shanks-edit.el --- Editing Pony with the help of the Shanks parser and checker  -*- lexical-binding: t -*-

;; Copyright (C) 2011, 2026 Thomas Munro

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Shanks parses and checks Pony, so it can help edit it.  In
;; `shanks-mode' it provides, through Emacs's usual interfaces:
;;
;;   - an index of types and methods for M-x imenu;
;;   - syntax, type and capability errors as you type, with Flymake;
;;   - the type of what is at point, or the method a call calls, in the
;;     echo area, with ElDoc;
;;   - completion, M-TAB or C-M-i, of the members of any receiver whose
;;     type the checker knows, with their signatures;
;;   - go to definition, M-., by the receiver's type;
;;   - inferred types of local variables shown inline
;;     (`shanks-edit-type-hints-mode');
;;   - an explanation of a type error by the checker's rules
;;     (`shanks-edit-explain-error').
;;
;; All of these use one analysis of the buffer's text, made when first
;; needed after a change (see `shanks-edit-analysis').  The checker is
;; incomplete, so where it doesn't know a type, they fall back to what
;; they can tell from declarations.  For ponyc's own view, use its
;; language server, pony-lsp, with Eglot: shanks.el tells Eglot about
;; it, so M-x eglot in a Pony buffer starts it if it is installed.  The
;; two work together: pony-lsp has no completion, which Shanks then
;; provides.
;;
;; Without ponylang-mode installed, .pony files open in
;; `shanks-pony-mode', which highlights and indents Pony simply.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'subr-x)
(require 'xref)
(require 'shanks-lexer)
(require 'shanks-parser)
(require 'shanks-runtime)

(declare-function shanks--find-package "shanks" (name from-dir))
(declare-function shanks-source-files "shanks" (path))
(defvar flymake-diagnostic-functions)

;;; Parsing, with caches

(defvar-local shanks-edit--buffer-cache nil
  "(TICK MODULE ERROR) for the current buffer: the last module parsed
successfully and the syntax error of the current text, if any.")

(defvar shanks-edit--file-cache (make-hash-table :test 'equal)
  "Map from file name to (MODIFICATION-TIME . MODULE).")

(defun shanks-edit--parse-buffer ()
  "Parse the current buffer, returning (MODULE ERROR).
MODULE is from the last text that parsed; ERROR is the syntax error in
the current text, (MESSAGE LINE), or nil."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car shanks-edit--buffer-cache) tick)
      (let ((old (nth 1 shanks-edit--buffer-cache))
            (shanks--package "$main"))
        (setq shanks-edit--buffer-cache
              (condition-case err
                  (list tick
                        (save-restriction
                          (widen)
                          (shanks-parse-tokens (shanks-lex-buffer)
                                               (or buffer-file-name (buffer-name))))
                        nil)
                (shanks-syntax-error
                 (list tick old (list (or (nth 3 err) (nth 1 err))
                                      (or (nth 2 err) 1))))))))
    (cdr shanks-edit--buffer-cache)))

(defun shanks-edit--parse-file (file)
  (let ((time (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file shanks-edit--file-cache)))
    (if (and cached (equal (car cached) time))
        (cdr cached)
      (let ((module (condition-case nil
                        (let ((shanks--package "$edit")) (shanks-parse-file file))
                      (error nil))))
        (puthash file (cons time module) shanks-edit--file-cache)
        module))))

(defun shanks-edit--modules ()
  "Modules of the program the current buffer belongs to, as (FILE . MODULE).
The buffer comes first, then the other files in its directory, then the
packages that these use (their source, where it can be found)."
  (let* ((this (car (shanks-edit--parse-buffer)))
         (file buffer-file-name)
         (dir (if file (file-name-directory file) default-directory))
         (result (and this (list (cons (or file (buffer-name)) this))))
         (others (and file
                      (cl-loop for f in (directory-files dir t "\\.pony\\'")
                               unless (file-equal-p f file)
                               collect (cons f (shanks-edit--parse-file f)))))
         (seen (list (file-name-as-directory (expand-file-name dir)))))
    (setq result (append result (cl-remove-if-not #'cdr others)))
    ;; Packages named in `use' clauses, one level deep.
    (dolist (m (mapcar #'cdr result))
      (dolist (use (shanks-module-uses m))
        (let* ((name (if (consp use) (car use) use))
               (pkg (and (stringp name) (not (string-match-p ":" name))
                         (ignore-errors (shanks--find-package name dir)))))
          (when (and pkg (not (member pkg seen)))
            (push pkg seen)
            (dolist (f (directory-files pkg t "\\.pony\\'"))
              (let ((m2 (shanks-edit--parse-file f)))
                (when m2 (setq result (append result (list (cons f m2)))))))))))
    result))

(defun shanks-edit--entities ()
  "All entities of the program, as (FILE . ENTITY)."
  (cl-loop for (file . m) in (shanks-edit--modules)
           append (mapcar (lambda (e) (cons file e)) (shanks-module-entities m))))

;;; What the checker knows
;;
;; The features below ask the checker about the buffer.  Each change to
;; the text is analysed once, when something first asks: the buffer is
;; parsed noting where each node came from (`shanks-node-spans'), and
;; checked noting each expression's type, the method each call calls,
;; and for each subtyping error, why (`shanks-check-node-types' and the
;; tables beside it).  Where the checker doesn't know, the features do
;; what they did before it existed: guess from what is written down.

(declare-function shanks-check-buffer-program "shanks-check")
(declare-function shanks-check-members-of "shanks-check")
(declare-function shanks-check-type-string "shanks-check")
(declare-function shanks-check-unknown-p "shanks-check")
(declare-function shanks-check-find-method "shanks-check")
(declare-function shanks-check-find-field "shanks-check")
(declare-function shanks-check-entity "shanks-check")
(declare-function shanks-rules-format-trace "shanks-rules")
(declare-function shanks-check-explanation-text "shanks-check")
(defvar shanks-check-node-types)
(defvar shanks-check-node-envs)
(defvar shanks-check-node-targets)
(defvar shanks-check-error-traces)
(defvar shanks-check-last-entities)
(defvar shanks-check--entities)
(defvar shanks-check--tparams)

(defcustom shanks-edit-check t
  "Whether Shanks checks the program as you edit: for errors in Flymake,
and for the types that completion, ElDoc and the other features use."
  :type 'boolean :group 'shanks)

(cl-defstruct (shanks-edit-analysis (:constructor shanks-edit--make-analysis) (:copier nil))
  "What the parser and checker found in one version of a buffer's text.
MODULE is nil if the text doesn't parse.  SPANS maps nodes to their
\(START . END); TYPES, ENVS and TARGETS map nodes to their types, the
type parameters in scope and the methods that calls call; TRACES maps
errors to explanations; ENTITIES is the program's types; ERRORS is
what the checker found, as (LINE MESSAGE)."
  tick module spans types envs targets traces entities errors)

(defvar-local shanks-edit--analysis nil
  "The analysis of the buffer's text, for the tick it records.")

(defun shanks-edit--analyse (file)
  "Parse and check the current buffer as FILE, returning an analysis."
  (let* ((spans (make-hash-table :test 'eq))
         (module (condition-case nil
                     (let ((shanks-node-spans spans)
                           (shanks--package "$main"))
                       (save-restriction
                         (widen)
                         (shanks-parse-tokens (shanks-lex-buffer) file)))
                   (shanks-syntax-error nil))))
    (if (not (and module shanks-edit-check))
        (shanks-edit--make-analysis :module module :spans spans)
      (require 'shanks-check)
      (let ((shanks-check-node-types (make-hash-table :test 'eq))
            (shanks-check-node-envs (make-hash-table :test 'eq))
            (shanks-check-node-targets (make-hash-table :test 'eq))
            (shanks-check-error-traces (make-hash-table :test 'eq))
            (shanks-check-last-entities nil))
        (let ((errors (condition-case nil
                          (let ((shanks--package "$main"))
                            (shanks-check-buffer-program module (and (file-name-absolute-p file) file) t))
                        (error nil))))
          (shanks-edit--make-analysis
           :module module :spans spans :types shanks-check-node-types
           :envs shanks-check-node-envs :targets shanks-check-node-targets
           :traces shanks-check-error-traces :entities shanks-check-last-entities
           :errors errors))))))

(defun shanks-edit-analysis ()
  "The analysis of the current buffer's text, made if need be."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (and shanks-edit--analysis
                 (eql (shanks-edit-analysis-tick shanks-edit--analysis) tick))
      (let ((a (shanks-edit--analyse (or buffer-file-name (buffer-name)))))
        (setf (shanks-edit-analysis-tick a) tick)
        (setq shanks-edit--analysis a)
        (when (shanks-edit-analysis-module a)
          (setq shanks-edit--buffer-cache (list tick (shanks-edit-analysis-module a) nil)))))
    shanks-edit--analysis))

(defun shanks-edit--analyse-with (pos text)
  "An analysis of the buffer as it would be with TEXT inserted at POS.
Positions before POS are the same as in the buffer."
  (let ((file (or buffer-file-name (buffer-name)))
        (source (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
    (with-temp-buffer
      (insert source)
      (goto-char pos)
      (insert text)
      (shanks-edit--analyse file))))

(defun shanks-edit--nodes-at (analysis pos)
  "The nodes whose text includes POS, as (NODE . SPAN), innermost first."
  (let ((found nil))
    (when (shanks-edit-analysis-spans analysis)
      (maphash (lambda (node span)
                 (when (and (<= (car span) pos) (<= pos (cdr span)))
                   (push (cons node span) found)))
               (shanks-edit-analysis-spans analysis)))
    (sort found (lambda (a b) (< (- (cddr a) (cadr a)) (- (cddr b) (cadr b)))))))

(defun shanks-edit--type-of (analysis node)
  "NODE's type, if the checker found one it knows."
  (let ((types (shanks-edit-analysis-types analysis)))
    (and types
         (let ((type (gethash node types)))
           (and type (not (shanks-check-unknown-p type)) type)))))

(defun shanks-edit--type-string (type)
  "TYPE, from the checker, as ponyc writes types, except that an alias
marker that changes nothing (val!, box!, ref!, tag!) is left out."
  (cl-labels ((tidy (ty)
                (shanks-case ty
                  ((nom n a c '!) :if (memq c '(val box ref tag)) (list 'nom n (mapcar #'tidy a) c nil))
                  ((nom n a c e) (list 'nom n (mapcar #'tidy a) c e))
                  ((param n c '!) :if (memq c '(val box ref tag)) (list 'param n c nil))
                  (((union isect tuple) . ts) (cons (car ty) (mapcar #'tidy ts)))
                  ((arrow l r) (list 'arrow (tidy l) (tidy r)))
                  (_ ty))))
    (shanks-check-type-string (tidy type))))

(defun shanks-edit--show-value (x)
  "X, a type or a capability from the checker, as text."
  (cond ((null x) "")
        ((symbolp x) (symbol-name x))
        ((consp x) (shanks-check-type-string x))
        (t (format "%s" x))))

(defun shanks-edit--name-span (node span)
  "Where the name is in NODE, a member access (dot E NAME ...) at SPAN."
  (shanks-case node
    ((dot _ name nil) (cons (- (cdr span) (length (symbol-name name))) (cdr span)))
    ((dot _ name _)
     (save-excursion
       (goto-char (car span))
       (when (re-search-forward (concat "\\.\\(" (regexp-quote (symbol-name name)) "\\)\\_>")
                                (cdr span) t)
         (cons (match-beginning 1) (match-end 1)))))))

(defun shanks-edit--call-at (analysis pos &optional on-name)
  "The innermost call at POS that the checker resolved, as
\(NODE SPAN METHOD ENTITY . SUBST).  ON-NAME means POS must be on the
method's name."
  (let ((targets (shanks-edit-analysis-targets analysis)))
    (when targets
      (cl-loop for (node . span) in (shanks-edit--nodes-at analysis pos)
               for target = (and (eq (car-safe node) 'call) (gethash node targets))
               when (and target
                         (or (not on-name)
                             (let* ((f (nth 1 node))
                                    (fspan (gethash f (shanks-edit-analysis-spans analysis)))
                                    (name (and fspan (shanks-edit--name-span f fspan))))
                               (if name (and (<= (car name) pos) (<= pos (cdr name)))
                                 ;; foo(...), a call on this: the name is foo.
                                 (and (eq (car-safe f) 'ref) fspan
                                      (<= (car fspan) pos) (<= pos (cdr fspan)))))))
               return (cons node (cons span target))))))

(defun shanks-edit--method-doc (method entity)
  "A line describing METHOD of ENTITY: its signature and documentation."
  (format "%s%s" (shanks-edit-signature method (shanks-entity-name entity))
          (let ((d (shanks-edit--first-line (shanks-method-doc method))))
            (if d (concat "  -- " d) ""))))

;;; Typed completion

(defun shanks-edit--member-op-before (pos)
  "Where the `.', `.>' or `~' just before POS begins, if there is one."
  (save-excursion
    (goto-char pos)
    (when (looking-back "\\(\\.>\\|\\.\\|~\\)" (max (point-min) (- pos 2)))
      (match-beginning 0))))

(defun shanks-edit--receiver-at (analysis end)
  "The innermost expression ending at END that the checker typed, as
\(NODE . TYPE)."
  (cl-loop for node being the hash-keys of (shanks-edit-analysis-spans analysis)
           using (hash-values span)
           for type = (and (= (cdr span) end) (shanks-edit--type-of analysis node))
           when type
           collect (list node type (- (cdr span) (car span))) into found
           finally return (let ((best (car (sort found (lambda (a b) (< (nth 2 a) (nth 2 b)))))))
                            (and best (cons (nth 0 best) (nth 1 best))))))

(defconst shanks-edit--cap-users
  '((box iso trn ref val box) (ref iso trn ref) (val val) (iso iso) (trn iso trn)
    (tag iso trn ref val box tag))
  "For each receiver capability a method may ask for, the capabilities
of the values it can be called on (roughly: iso and trn receivers may
be recovered).")

(defun shanks-edit--method-cap (method)
  "The receiver capability METHOD asks for; nil for a constructor, which
can be called whatever the receiver."
  (shanks-case (shanks-method-kind method)
    ('new nil)
    ('be 'tag)
    (_ (or (shanks-method-cap method) 'box))))

(defun shanks-edit--typed-members (analysis start)
  "The members that can follow the `.' before START, as the checker sees
it: (RECEIVER-TYPE . MEMBERS), or nil if it can't tell."
  (let ((op (shanks-edit--member-op-before start)))
    (when (and op shanks-edit-check)
      (let* ((receiver (or (shanks-edit--receiver-at analysis op)
                           ;; Mid-edit, x. alone may not parse: try with a
                           ;; name after it, and then with blocks such as
                           ;; `try ...' closed too.
                           (cl-loop for text in '("shanks_complete_" "shanks_complete_ end"
                                                  "shanks_complete_ end end")
                                    for a2 = (shanks-edit--analyse-with start text)
                                    when (shanks-edit-analysis-module a2)
                                    return (progn (setq analysis a2)
                                                  (shanks-edit--receiver-at a2 op))))))
        (when receiver
          (let ((members (cl-remove-if #'shanks-edit--private-elsewhere-p
                                       (shanks-check-members-of
                                        (cdr receiver) (shanks-edit-analysis-entities analysis)
                                        (gethash (car receiver) (shanks-edit-analysis-envs analysis))))))
            (and members (cons (cdr receiver) members))))))))

(defun shanks-edit--private-elsewhere-p (member)
  "Whether MEMBER, from `shanks-check-members-of', is private (its name
starts with _) to a package other than the buffer's, so can't be used."
  (and (string-prefix-p "_" (symbol-name (car member)))
       (let ((entity (shanks-case (cdr member)
                       ((method _ e . _) e)
                       ((field _ e) e))))
         (and entity (not (member (shanks-entity-package entity) '("$main" nil)))))))

(defun shanks-edit--member-annotation (member rtype)
  "Annotation for MEMBER, from `shanks-check-members-of', after a value
of type RTYPE."
  (shanks-case (cdr member)
    ((method m . _)
     (let* ((need (shanks-edit--method-cap m))
            (have (and (memq (car-safe rtype) '(nom param))
                       (nth (if (eq (car rtype) 'nom) 3 2) rtype)))
            (callable (or (null need) (not (symbolp have))
                          (memq have (cdr (assq need shanks-edit--cap-users))))))
       (format " %s%s(%s)%s%s"
               (shanks-method-kind m)
               (let ((c (or need (shanks-method-cap m)))) (if c (format " %s" c) ""))
               (mapconcat (lambda (p) (symbol-name (car p))) (shanks-method-params m) ", ")
               (if (and (shanks-method-ret m) (not (eq (shanks-method-kind m) 'new)))
                   (concat ": " (shanks-edit-type-string (shanks-method-ret m)))
                 "")
               (if callable "" (format "  [needs %s; this is %s]" need have)))))
    ((field f _) (format " %s: %s" (car f) (shanks-edit-type-string (nth 2 f))))))

;;; Describing types and signatures

(defun shanks-edit-type-string (ty)
  "Pony syntax for the type TY, as the parser represents it, with the
capability written in it, if any (see `shanks-caps')."
  (let ((cap (and (consp ty) (gethash ty shanks-caps))))
    (concat (shanks-edit--bare-type-string ty)
            (if (car cap) (format " %s" (car cap)) "")
            (if (cdr cap) (format "%s" (cdr cap)) ""))))

(defun shanks-edit--bare-type-string (ty)
  (shanks-case ty
    ('nil "None")
    ((nom name args)
     (if args (format "%s[%s]" name (mapconcat #'shanks-edit-type-string args ", "))
       (symbol-name name)))
    ((union . ts) (concat "(" (mapconcat #'shanks-edit-type-string ts " | ") ")"))
    ((isect . ts) (concat "(" (mapconcat #'shanks-edit-type-string ts " & ") ")"))
    ((ttuple . ts) (concat "(" (mapconcat #'shanks-edit-type-string ts ", ") ")"))
    ((arrow l r) (concat (shanks-edit-type-string l) "->" (shanks-edit-type-string r)))
    ('(thistype) "this")
    ((cap name) (symbol-name name))
    ((lambdatype params ret)
     (format "{(%s)%s}" (mapconcat #'shanks-edit-type-string params ", ")
             (if ret (concat ": " (shanks-edit-type-string ret)) "")))
    (_ "?")))

(defun shanks-edit-signature (method &optional owner)
  "The declaration of METHOD, as Pony source, with OWNER. before its name."
  (format "%s %s%s%s(%s)%s%s"
          (shanks-method-kind method)
          (if owner (format "%s." owner) "")
          (shanks-method-name method)
          (if (shanks-method-tparams method)
              (format "[%s]" (mapconcat (lambda (p) (symbol-name (car p)))
                                        (shanks-method-tparams method) ", "))
            "")
          (mapconcat (lambda (p)
                       (concat (symbol-name (nth 0 p)) ": " (shanks-edit-type-string (nth 1 p))
                               (if (nth 2 p) " = ..." "")))
                     (shanks-method-params method) ", ")
          (if (and (shanks-method-ret method) (not (eq (shanks-method-kind method) 'new)))
              (concat ": " (shanks-edit-type-string (shanks-method-ret method)))
            "")
          (if (shanks-method-partial method) " ?" "")))

(defun shanks-edit--first-line (doc)
  (and (stringp doc)
       (let ((s (string-trim (decode-coding-string doc 'utf-8))))
         (and (not (string-empty-p s)) (car (split-string s "\n"))))))

;;; Where point is

(defun shanks-edit--line-pos (line)
  (save-excursion (save-restriction (widen) (goto-char (point-min))
                                    (forward-line (1- line)) (point))))

(defun shanks-edit--context ()
  "The entity and method of the current buffer that point is in, as a cons."
  (let ((module (car (shanks-edit--parse-buffer)))
        (line (line-number-at-pos))
        (entity nil) (method nil))
    (when module
      (dolist (e (shanks-module-entities module))
        (when (and (shanks-entity-line e) (<= (shanks-entity-line e) line))
          (setq entity e)))
      (when entity
        (dolist (m (shanks-entity-method-list entity))
          (when (and (shanks-method-line m) (<= (shanks-method-line m) line))
            (setq method m)))))
    (cons entity method)))

(defun shanks-edit--method-start ()
  "Position of the start of the method point is in, or of the buffer."
  (let ((m (cdr (shanks-edit--context))))
    (if (and m (shanks-method-line m)) (shanks-edit--line-pos (shanks-method-line m)) (point-min))))

(defconst shanks-edit--id "[a-z_][A-Za-z0-9_']*")

(defun shanks-edit--locals ()
  "Variables declared in the current method before point, innermost
first, as (NAME POSITION TYPE-NAME-OR-NIL)."
  (let ((result nil)
        (method (cdr (shanks-edit--context)))
        (limit (point))
        (case-fold-search nil))
    (save-excursion
      (goto-char (shanks-edit--method-start))
      ;; let x: T, or let x = T(...) or T.create(...), whose type is T.
      (while (re-search-forward
              (concat "\\_<\\(?:let\\|var\\|for\\)\\s-+\\(" shanks-edit--id "\\)"
                      "\\(?:\\s-*:\\s-*\\(_?[A-Z][A-Za-z0-9_]*\\)"
                      "\\|\\s-*=\\s-*\\(?:recover\\s-+\\(?:[a-z]+\\s-+\\)?\\)?\\(_?[A-Z][A-Za-z0-9_]*\\)\\(?:\\[[^]\n]*\\]\\)?\\(?:(\\|\\.create\\_>\\)\\)?")
              limit t)
        (unless (nth 8 (syntax-ppss))
          (push (list (match-string-no-properties 1) (match-beginning 1)
                      (or (match-string-no-properties 2) (match-string-no-properties 3)))
                result))))
    (when method
      (dolist (p (shanks-method-params method))
        (unless (assoc (symbol-name (car p)) result)
          (setq result (append result
                               (list (list (symbol-name (car p))
                                           (save-excursion
                                             (goto-char (shanks-edit--method-start))
                                             (and (re-search-forward
                                                   (concat "\\_<" (regexp-quote (symbol-name (car p)))
                                                           "\\s-*:")
                                                   limit t)
                                                  (match-beginning 0)))
                                           (shanks-case (nth 1 p) ((nom n _) (symbol-name n))))))))))
    result))

(defun shanks-edit--find-entity (name)
  (cl-loop for (_ . e) in (shanks-edit--entities)
           when (equal (symbol-name (shanks-entity-name e)) name) return e))

(defun shanks-edit--receiver-type (word)
  "The type that the receiver WORD names, as a symbol, if it can be told."
  (cond ((null word) nil)
        ((equal word "this") (let ((e (car (shanks-edit--context))))
                               (and e (shanks-entity-name e))))
        ((let ((case-fold-search nil)) (string-match-p "\\`_?[A-Z]" word)) (intern word))
        (t (let ((local (assoc word (shanks-edit--locals))))
             (if local
                 (and (nth 2 local) (intern (nth 2 local)))
               ;; A field of the current entity?
               (let* ((e (car (shanks-edit--context)))
                      (f (and e (cl-find (intern word) (shanks-entity-fields e)
                                         :key #'cadr))))
                 (shanks-case (nth 2 f) ((nom n _) n))))))))

(defun shanks-edit--members (type)
  "Names of the methods and fields of TYPE, a symbol, as (NAME . WHAT).
WHAT is a method, a field list, or a string for a built-in method."
  (let ((entity (shanks-edit--find-entity (symbol-name type)))
        (result nil))
    (when entity
      (dolist (f (shanks-entity-fields entity))
        (push (cons (symbol-name (nth 1 f)) f) result))
      (dolist (m (shanks-entity-method-list entity))
        (push (cons (symbol-name (shanks-method-name m)) m) result))
      ;; Methods from the traits and interfaces it provides.
      (dolist (p (shanks-entity-provides entity))
        (shanks-case p
          ((nom n _) (unless (eq n type)
                          (setq result (append result (shanks-edit--members n))))))))
    (let ((native (gethash type shanks-native-types)))
      (when native
        (maphash (lambda (k _v) (push (cons (symbol-name k) (format "%s.%s" type k)) result))
                 (plist-get native :methods))))
    (nreverse result)))

(defun shanks-edit--receiver-before (pos)
  "The word before the `.' that precedes POS, or nil if there is none."
  (save-excursion
    (goto-char pos)
    (when (looking-back "\\(\\_<[A-Za-z_][A-Za-z0-9_']*\\|[])]\\??\\)\\s-*\\.>?~?" (line-beginning-position))
      (let ((m (match-string-no-properties 1)))
        (if (string-match-p "\\`[])]" m) :unknown m)))))

;;; imenu

(defun shanks-edit-imenu-index ()
  "An index of the types and methods in the buffer, for imenu."
  (let ((module (car (shanks-edit--parse-buffer))))
    (when module
      (cl-loop for e in (shanks-module-entities module)
               when (shanks-entity-line e)
               collect
               (let ((head (cons (format "%s %s" (shanks-entity-kind e) (shanks-entity-name e))
                                 (shanks-edit--line-pos (shanks-entity-line e)))))
                 (if (shanks-entity-method-list e)
                     (cons (symbol-name (shanks-entity-name e))
                           (cons head
                                 (cl-loop for m in (shanks-entity-method-list e)
                                          when (shanks-method-line m)
                                          collect (cons (format "%s %s" (shanks-method-kind m)
                                                                (shanks-method-name m))
                                                        (shanks-edit--line-pos (shanks-method-line m))))))
                   head))))))

;;; Flymake

(defun shanks-edit--diagnostic (line message)
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line (1- (or line 1)))
      (skip-chars-forward " \t")
      (flymake-make-diagnostic (current-buffer) (point)
                               (max (1+ (point)) (line-end-position))
                               :error message))))

(defun shanks-edit-flymake (report-fn &rest _)
  "Flymake backend: report the buffer's syntax error, if it has one, and
otherwise what the checker finds (see `shanks-edit-check')."
  (let ((analysis (shanks-edit-analysis)))
    (shanks-edit--update-hints analysis)
    (funcall report-fn
             (if (shanks-edit-analysis-module analysis)
                 (unless (shanks-edit--eglot-p)
                   (mapcar (lambda (e) (shanks-edit--diagnostic (car e) (cadr e)))
                           (shanks-edit-analysis-errors analysis)))
               (shanks-let (((_ err) (shanks-edit--parse-buffer)))
                 (and err (list (shanks-edit--diagnostic (nth 1 err) (nth 0 err)))))))))

;;; xref

(defun shanks-edit--eglot-p ()
  "Non-nil if Eglot, and so a real language server, looks after this buffer."
  (bound-and-true-p eglot--managed-mode))

(defun shanks-edit-xref-backend ()
  (unless (shanks-edit--eglot-p) 'shanks))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql shanks)))
  (let ((bounds (bounds-of-thing-at-point 'symbol)))
    (when bounds
      (propertize (buffer-substring-no-properties (car bounds) (cdr bounds))
                  'shanks-receiver (shanks-edit--receiver-before (car bounds))
                  'shanks-pos (point)))))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql shanks)))
  (let ((names nil))
    (dolist (fe (shanks-edit--entities))
      (let ((e (cdr fe)))
        (push (symbol-name (shanks-entity-name e)) names)
        (dolist (m (shanks-entity-method-list e))
          (push (symbol-name (shanks-method-name m)) names))))
    (delete-dups names)))

(defun shanks-edit--location (file line)
  (let ((buffer (get-buffer file)))
    (if (and buffer (not (buffer-file-name buffer)))
        (xref-make-buffer-location buffer (with-current-buffer buffer
                                            (shanks-edit--line-pos line)))
      (xref-make-file-location file line 0))))

(defun shanks-edit--typed-definition (pos)
  "Where the method or field named at POS is defined, by the checker's
types: an xref, or nil if it can't tell."
  (let* ((analysis (shanks-edit-analysis))
         (call (shanks-edit--call-at analysis pos t))
         (found
          (if call
              (cddr call)
            ;; A member read, x.f: look it up in the receiver's type.
            (cl-loop for (node . span) in (shanks-edit--nodes-at analysis pos)
                     for name = (and (eq (car-safe node) 'dot) (shanks-edit--name-span node span))
                     for rtype = (and name (<= (car name) pos) (<= pos (cdr name))
                                      (shanks-edit--type-of analysis (nth 1 node)))
                     when rtype
                     return (let ((shanks-check--entities (shanks-edit-analysis-entities analysis))
                                  (shanks-check--tparams
                                   (gethash (nth 1 node) (shanks-edit-analysis-envs analysis))))
                              (or (ignore-errors (shanks-check-find-method rtype (nth 2 node)))
                                  (shanks-case rtype
                                    ((nom n . _)
                                     (let* ((e (shanks-check-entity n))
                                            (f (and e (shanks-check-find-field e (nth 2 node)))))
                                       (and f (list f e)))))))))))
    (when found
      (let* ((what (car found)) (entity (cadr found))
             (file (shanks-entity-file entity))
             (line (if (shanks-method-p what) (shanks-method-line what)
                     (gethash what shanks-field-lines))))
        (when (and file line)
          (xref-make (if (shanks-method-p what) (shanks-edit-signature what (shanks-entity-name entity))
                       (format "%s.%s %s: %s" (shanks-entity-name entity) (nth 0 what) (nth 1 what)
                               (shanks-edit-type-string (nth 2 what))))
                     (shanks-edit--location file line)))))))

(cl-defmethod xref-backend-definitions ((_backend (eql shanks)) identifier)
  (let ((pos (get-text-property 0 'shanks-pos identifier)))
    (or (and pos shanks-edit-check
             (let ((x (ignore-errors (shanks-edit--typed-definition pos)))) (and x (list x))))
        (shanks-edit--definitions identifier))))

(defun shanks-edit--definitions (identifier)
  "Definitions of IDENTIFIER found by name, the receiver's type guessed."
  (let* ((receiver (get-text-property 0 'shanks-receiver identifier))
         (local (and (not receiver) (assoc identifier (shanks-edit--locals))))
         (results nil))
    (if (and local (nth 1 local))
        (list (xref-make (format "%s (local)" identifier)
                         (xref-make-buffer-location (current-buffer) (nth 1 local))))
      (let* ((type (and (stringp receiver) (shanks-edit--receiver-type receiver)))
             (name (intern identifier)))
        (dolist (fe (shanks-edit--entities))
          (let ((file (car fe)) (e (cdr fe)))
            (when (and (eq (shanks-entity-name e) name) (shanks-entity-line e))
              (push (xref-make (format "%s %s" (shanks-entity-kind e) name)
                               (shanks-edit--location file (shanks-entity-line e)))
                    results))
            (when (or (null type) (eq type (shanks-entity-name e)))
              (dolist (m (shanks-entity-method-list e))
                (when (and (eq (shanks-method-name m) name) (shanks-method-line m))
                  (push (xref-make (shanks-edit-signature m (shanks-entity-name e))
                                   (shanks-edit--location file (shanks-method-line m)))
                        results)))
              (dolist (f (shanks-entity-fields e))
                (when (and (eq (nth 1 f) name) (gethash f shanks-field-lines))
                  (push (xref-make (format "%s.%s %s: %s" (shanks-entity-name e) (nth 0 f) name
                                           (shanks-edit-type-string (nth 2 f)))
                                   (shanks-edit--location file (gethash f shanks-field-lines)))
                        results))))))
        ;; With a known receiver type and nothing found, its supertypes
        ;; may still define it: look everywhere.
        (when (and type (null results))
          (setq results (shanks-edit--definitions (substring-no-properties identifier))))
        (nreverse results)))))

;;; ElDoc

(defun shanks-edit--describe (name receiver &optional called)
  "A one-line description of NAME, used after RECEIVER (a word or nil).
CALLED means NAME is being called: for a type, describe its constructor."
  (let* ((type (and (stringp receiver) (shanks-edit--receiver-type receiver)))
         (sym (intern name))
         (candidates nil))
    (when (and called (null receiver)
               (let ((case-fold-search nil)) (string-match-p "\\`_?[A-Z]" name)))
      (let* ((e (shanks-edit--find-entity name))
             (ctor (and e (cl-find 'create (shanks-entity-method-list e)
                                   :key #'shanks-method-name))))
        (when ctor
          (push (shanks-edit-signature ctor (shanks-entity-name e)) candidates))))
    (dolist (fe (shanks-edit--entities))
      (let ((e (cdr fe)))
        (when (and (eq (shanks-entity-name e) sym) (null receiver) (null candidates))
          (push (format "%s %s%s%s" (shanks-entity-kind e) sym
                        (if (shanks-entity-provides e)
                            (concat " is " (mapconcat #'shanks-edit-type-string
                                                      (shanks-entity-provides e) " & "))
                          "")
                        (let ((d (shanks-edit--first-line (shanks-entity-doc e))))
                          (if d (concat "  -- " d) "")))
                candidates))
        (when (or (null type) (eq type (shanks-entity-name e)))
          (dolist (m (shanks-entity-method-list e))
            (when (eq (shanks-method-name m) sym)
              (push (format "%s%s" (shanks-edit-signature m (shanks-entity-name e))
                            (let ((d (shanks-edit--first-line (shanks-method-doc m))))
                              (if d (concat "  -- " d) "")))
                    candidates))))))
    (when (and (null candidates) type
               (gethash type shanks-native-types)
               (gethash sym (plist-get (gethash type shanks-native-types) :methods)))
      (push (format "%s.%s (built in)" type sym) candidates))
    (setq candidates (nreverse candidates))
    (when candidates
      (concat (car candidates)
              (if (cdr candidates) (format "  [and %d more]" (length (cdr candidates))) "")))))

(defun shanks-edit--typed-eldoc (pos)
  "What the checker knows at POS, as one line, or nil."
  (let ((analysis (shanks-edit-analysis)))
    (when (shanks-edit-analysis-types analysis)
      (let ((call (shanks-edit--call-at analysis pos t)))
        (if call
            (shanks-edit--method-doc (nth 2 call) (nth 3 call))
          (let ((in-name (save-excursion (goto-char pos)
                                         (looking-back "\\sw\\|\\s_" (max (point-min) (1- pos)))))
                (at-name (save-excursion (goto-char pos) (looking-at "\\sw\\|\\s_"))))
            (or
             ;; Within or at the end of a name: its type.
             (and in-name (shanks-edit--type-doc analysis pos))
             ;; Inside a call's arguments: the method being called.
             (let ((outer (shanks-edit--call-at analysis pos)))
               (and outer (shanks-edit--method-doc (nth 2 outer) (nth 3 outer))))
             ;; At the start of a name, outside any call.
             (and at-name (shanks-edit--type-doc analysis pos)))))))))

(defun shanks-edit--type-doc (analysis pos)
  "The innermost named thing at POS with a type, and its type, as text."
  (cl-loop for (node . span) in (shanks-edit--nodes-at analysis pos)
           for type = (and (memq (car-safe node) '(ref dot let var this lit str call consume recover))
                           (shanks-edit--type-of analysis node))
           when type
           return (format "%s : %s"
                          (let ((text (buffer-substring-no-properties (car span) (cdr span))))
                            (if (> (length text) 40) (concat (substring text 0 37) "...") text))
                          (shanks-edit--type-string type))))

(defun shanks-edit-eldoc (callback &rest _)
  "ElDoc function: describe the method being called, or the name at point."
  (unless (or (shanks-edit--eglot-p) (nth 8 (syntax-ppss)))
    (let ((doc
           (or (and shanks-edit-check (ignore-errors (shanks-edit--typed-eldoc (point))))
               (let ((open (nth 1 (syntax-ppss))))
                 (when (and open (eq (char-after open) ?\())
                   (save-excursion
                     (goto-char open)
                     (let ((bounds (bounds-of-thing-at-point 'symbol)))
                       (when (and (not bounds) (> (point) (point-min)))
                         (backward-char)
                         (setq bounds (bounds-of-thing-at-point 'symbol)))
                       (when bounds
                         (shanks-edit--describe
                          (buffer-substring-no-properties (car bounds) (cdr bounds))
                          (shanks-edit--receiver-before (car bounds))
                          t))))))
               (let ((bounds (bounds-of-thing-at-point 'symbol)))
                 (when bounds
                   (shanks-edit--describe
                    (buffer-substring-no-properties (car bounds) (cdr bounds))
                    (shanks-edit--receiver-before (car bounds))))))))
      (when doc (funcall callback doc)))))

;;; Completion

(defconst shanks-edit-keywords
  '("actor" "as" "be" "break" "class" "compile_error" "compile_intrinsic"
    "consume" "continue" "digestof" "do" "else" "elseif" "embed" "end" "error"
    "false" "for" "fun" "if" "ifdef" "iftype" "in" "interface" "is" "isnt"
    "let" "match" "new" "not" "object" "primitive" "recover" "repeat" "return"
    "struct" "then" "this" "trait" "true" "try" "type" "until" "use" "var"
    "where" "while" "with" "and" "or" "xor" "addressof" "__loc"
    "iso" "trn" "ref" "val" "box" "tag")
  "Pony's keywords.")

(defun shanks-edit-completion-at-point ()
  "Complete the name at point: a member after `.', otherwise any name."
  (unless (nth 8 (syntax-ppss))
    (let* ((bounds (or (bounds-of-thing-at-point 'symbol) (cons (point) (point))))
           (start (car bounds))
           (receiver (shanks-edit--receiver-before start))
           (members nil)
           (typed (and receiver (ignore-errors
                                  (shanks-edit--typed-members (shanks-edit-analysis) start))))
           (table
            (if typed
                (mapcar (lambda (m) (symbol-name (car m))) (cdr typed))
              (if receiver
                (let ((type (and (stringp receiver) (shanks-edit--receiver-type receiver))))
                  (setq members
                        (if type (shanks-edit--members type)
                          ;; Unknown receiver: every method we know of.
                          (cl-loop for (_ . e) in (shanks-edit--entities)
                                   append (mapcar (lambda (m) (cons (symbol-name (shanks-method-name m)) m))
                                                  (shanks-entity-method-list e)))))
                  (delete-dups (mapcar #'car members)))
              (let* ((context (shanks-edit--context))
                     (own (and (car context) (shanks-edit--members (shanks-entity-name (car context))))))
                (setq members own)
                (delete-dups
                 (append (mapcar #'car (shanks-edit--locals))
                         (mapcar #'car own)
                         (mapcar (lambda (fe) (symbol-name (shanks-entity-name (cdr fe))))
                                 (shanks-edit--entities))
                         (let (names) (maphash (lambda (k _) (push (symbol-name k) names))
                                               shanks-native-types)
                              names)
                         shanks-edit-keywords)))))))
      (list start (cdr bounds) table
            :exclusive 'no
            :annotation-function
            (lambda (c)
              (let ((what (cdr (assoc c members)))
                    (typed-member (and typed (assq (intern c) (cdr typed)))))
               (if typed-member (shanks-edit--member-annotation typed-member (car typed))
                (cond ((shanks-method-p what)
                       (format " %s(%s)" (shanks-method-kind what)
                               (mapconcat (lambda (p) (symbol-name (car p)))
                                          (shanks-method-params what) ", ")))
                      ((and (consp what) (memq (car what) '(var let embed)))
                       (format " %s: %s" (car what) (shanks-edit-type-string (nth 2 what))))
                      ((stringp what) " (built in)")))))
            :company-docsig
            (lambda (c)
              (let ((typed-member (and typed (assq (intern c) (cdr typed))))
                    (what (cdr (assoc c members))))
                (cond ((eq (nth 1 typed-member) 'method)
                       (shanks-edit--method-doc (nth 2 typed-member) (nth 3 typed-member)))
                      ((shanks-method-p what) (shanks-edit-signature what)))))))))

;;; A simple major mode, for when ponylang-mode is not installed

(defvar shanks-pony-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?' "_" table)
    (modify-syntax-entry ?_ "_" table)
    (dolist (c '(?+ ?- ?= ?< ?> ?& ?| ?! ?% ?~ ?^))
      (modify-syntax-entry c "." table))
    table))

(defconst shanks-pony-font-lock-keywords
  `((,(concat "\\_<\\(?:actor\\|class\\|primitive\\|trait\\|interface\\|struct\\|type\\)\\_>"
              "\\(?:\\s-+\\(?:iso\\|trn\\|ref\\|val\\|box\\|tag\\)\\)?\\s-+\\(_?[A-Z][A-Za-z0-9_]*\\)")
     1 font-lock-type-face)
    (,(concat "\\_<\\(?:fun\\|be\\|new\\)\\_>\\(?:\\s-+\\(?:iso\\|trn\\|ref\\|val\\|box\\|tag\\)\\)?"
              "\\s-+@?\\(" shanks-edit--id "\\)")
     1 font-lock-function-name-face)
    (,(regexp-opt '("iso" "trn" "ref" "val" "box" "tag" "this") 'symbols) . font-lock-builtin-face)
    (,(regexp-opt '("true" "false") 'symbols) . font-lock-constant-face)
    (,(regexp-opt (cl-set-difference shanks-edit-keywords
                                     '("iso" "trn" "ref" "val" "box" "tag" "this" "true" "false")
                                     :test #'equal)
                  'symbols)
     . font-lock-keyword-face)
    ("\\_<_?[A-Z][A-Za-z0-9_]*\\_>" . font-lock-type-face)
    ("\\_<\\(?:0x[0-9a-fA-F_]+\\|0b[01_]+\\|[0-9][0-9_]*\\(?:\\.[0-9_]+\\)?\\(?:[eE][-+]?[0-9]+\\)?\\)\\_>"
     . font-lock-constant-face)
    (,(concat "\\_<\\(?:let\\|var\\|embed\\)\\s-+\\(" shanks-edit--id "\\)")
     1 font-lock-variable-name-face))
  "Highlighting for `shanks-pony-mode'.")

(defcustom shanks-pony-indent-offset 2
  "Indentation of a block in `shanks-pony-mode'."
  :type 'integer
  :group 'shanks)

(defun shanks-pony--code-line ()
  "The current line without its comment and trailing space."
  (let ((end (save-excursion
               (end-of-line)
               (let ((ppss (syntax-ppss)))
                 (if (nth 4 ppss) (goto-char (nth 8 ppss))))
               (skip-chars-backward " \t")
               (point))))
    (buffer-substring-no-properties (line-beginning-position) end)))

(defun shanks-pony-indentation ()
  "The indentation the current line should have."
  (save-excursion
    (beginning-of-line)
    (let* ((this (string-trim (shanks-pony--code-line)))
           (offset shanks-pony-indent-offset))
      (cond
       ;; Inside a triple-quoted string: leave it alone.
       ((nth 3 (syntax-ppss (line-beginning-position))) (current-indentation))
       ((string-match-p "\\`\\(actor\\|class\\|primitive\\|trait\\|interface\\|struct\\|type\\|use\\)\\_>" this) 0)
       ;; Members of an object literal are indented under it.
       ((and (string-match-p "\\`\\(fun\\|be\\|new\\|var\\|let\\|embed\\)\\_>" this)
             (let ((opener (shanks-pony--opener)))
               (and opener (string-match-p "\\_<object\\_>" (cdr opener)))))
        (+ (car (shanks-pony--opener)) offset))
       ((string-match-p "\\`\\(fun\\|be\\|new\\|var\\|let\\|embed\\)\\_>" this)
        ;; A member if the last line that is not more deeply indented
        ;; starts an entity or a member.
        (let ((member nil) (done nil))
          (save-excursion
            (while (and (not done) (zerop (forward-line -1)))
              (let ((line (string-trim (shanks-pony--code-line))))
                (cond ((string-match-p "\\`\\(actor\\|class\\|primitive\\|trait\\|interface\\|struct\\)\\_>" line)
                       (setq member (and (string-match-p "\\`\\(fun\\|be\\|new\\|embed\\)\\_>" this) t)
                             done t)
                       (when (string-match-p "\\`\\(var\\|let\\)\\_>" this)
                         (setq member (= (current-indentation) 0))))
                      ((and (string-match-p "\\`\\(fun\\|be\\|new\\)\\_>" line)
                            (string-match-p "\\`\\(fun\\|be\\|new\\)\\_>" this))
                       (setq member t done t))
                      ((string-match-p "\\`\\(fun\\|be\\|new\\)\\_>" line)
                       (setq done t))))))
          (if member offset (shanks-pony--relative-indentation this offset))))
       (t (shanks-pony--relative-indentation this offset))))))

(defconst shanks-pony--opener-regexp
  "\\_<\\(if\\|ifdef\\|iftype\\|while\\|for\\|match\\|try\\|repeat\\|with\\|recover\\|object\\)\\_>")

(defun shanks-pony--count (regexp line)
  (let ((n 0) (start 0) (case-fold-search nil))
    (while (string-match regexp line start)
      (setq n (1+ n) start (match-end 0)))
    n))

(defun shanks-pony--balance (line)
  "Blocks LINE opens less those it closes."
  (let* ((code (replace-regexp-in-string "\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"" "\"\"" line))
         (opens (shanks-pony--count shanks-pony--opener-regexp code)))
    ;; In a match case, `if' starts a guard, not a block.
    (when (string-prefix-p "|" code)
      (setq opens (- opens (shanks-pony--count "\\_<if\\_>" code))))
    (- opens (shanks-pony--count "\\_<\\(end\\|until\\)\\_>" code))))

(defun shanks-pony--opener ()
  "The indentation and text of the line opening the block that the
current line is in, or nil."
  (save-excursion
    (let ((depth 0) (found nil))
      (while (and (not found) (zerop (forward-line -1)))
        (let ((line (string-trim (shanks-pony--code-line))))
          (cond ((string-match-p "\\`\\(actor\\|class\\|primitive\\|trait\\|interface\\|struct\\)\\_>" line)
                 (setq found 'none))
                (t (setq depth (- depth (shanks-pony--balance line)))
                   (when (< depth 0) (setq found (cons (current-indentation) line)))))))
      (and (consp found) found))))

(defun shanks-pony--statement-indentation ()
  "The indentation of the statement the current line belongs to: lines
inside parentheses or after a line ending in `=' continue the line
before them."
  (save-excursion
    (let ((done nil))
      (while (not done)
        (let ((open (car (nth 9 (syntax-ppss (line-beginning-position))))))
          (cond (open (goto-char open))
                ((and (save-excursion
                        (and (zerop (forward-line -1))
                             (string-match-p "=\\'" (string-trim (shanks-pony--code-line)))))
                      (zerop (forward-line -1))))
                (t (setq done t)))))
      (current-indentation))))

(defun shanks-pony--relative-indentation (this offset)
  (let ((prev-indent 0) (prev "") (paren nil))
    (save-excursion
      (while (and (zerop (forward-line -1))
                  (progn (setq prev (string-trim (shanks-pony--code-line)))
                         (string-empty-p prev))))
      (setq prev-indent
            ;; After a block ends, carry on at the indentation of the
            ;; statement that started it.
            (if (string-match-p "\\`end\\_>" prev)
                (let ((opener (shanks-pony--opener)))
                  (if opener
                      (save-excursion
                        (while (not (equal (string-trim (shanks-pony--code-line)) (cdr opener)))
                          (forward-line -1))
                        (shanks-pony--statement-indentation))
                    (current-indentation)))
              (shanks-pony--statement-indentation))))
    (setq paren (car (last (nth 9 (save-excursion (syntax-ppss (line-beginning-position)))))))
    (cond
     ;; Inside a triple-quoted string: leave it alone.
     ((nth 3 (save-excursion (syntax-ppss (line-beginning-position))))
      (current-indentation))
     ;; Inside parentheses or brackets: under the line that opened them.
     ((and paren (memq (char-after paren) '(?\( ?\[)))
      (save-excursion
        (goto-char paren)
        (+ (current-indentation) (if (string-match-p "\\`[])]" this) 0 offset))))
     ;; The value of an assignment, on the line after the `='.
     ((string-match-p "=\\'" prev) (+ prev-indent offset))
     ;; A closing keyword lines up with the line that opened the block.
     ((string-match-p "\\`\\(end\\|else\\|elseif\\|then\\|until\\)\\_>" this)
      (let ((opener (shanks-pony--opener)))
        (if opener (car opener) (max 0 (- prev-indent offset)))))
     ;; A match case lines up with `match' at the start of a line, and
     ;; is indented under it otherwise (let x = match y).
     ((string-prefix-p "|" this)
      (let ((opener (shanks-pony--opener)))
        (cond ((null opener) prev-indent)
              ((string-match-p "\\`match\\_>" (cdr opener)) (car opener))
              (t (+ (car opener) offset)))))
     ((or (> (shanks-pony--balance prev) 0)
          (string-match-p "\\(=>\\|\\_<\\(do\\|then\\|else\\|try\\|recover\\|repeat\\|object\\)\\)\\'" prev)
          (string-match-p "\\`\\(actor\\|class\\|primitive\\|trait\\|interface\\|struct\\)\\_>" prev))
      ;; Except after `match x' on its own line, whose cases come next.
      (if (string-match-p "\\`match\\_>" prev) prev-indent (+ prev-indent offset)))
     (t prev-indent))))

(defun shanks-pony-indent-line ()
  "Indent the current line as Pony."
  (interactive)
  (let ((column (shanks-pony-indentation))
        (offset (- (current-column) (current-indentation))))
    (indent-line-to column)
    (when (> offset 0) (forward-char offset))))

;;;###autoload
(define-derived-mode shanks-pony-mode prog-mode "Pony"
  "A simple major mode for Pony, for when ponylang-mode is not installed."
  :syntax-table shanks-pony-mode-syntax-table
  (setq-local font-lock-defaults '(shanks-pony-font-lock-keywords))
  ;; Triple-quoted strings may contain quotes.
  (setq-local syntax-propertize-function
              (syntax-propertize-rules
               ("\\(\"\\)\\(\"\\)\\(\"\\)" (1 "|") (2 ".") (3 "."))))
  (setq-local comment-start "// ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(//+\\|/\\*+\\)\\s *")
  (setq-local indent-line-function #'shanks-pony-indent-line)
  (setq-local electric-indent-chars (append '(?d ?e) electric-indent-chars))
  (setq-local indent-tabs-mode nil))

;;; Inferred types, shown inline

(defface shanks-edit-type-hint '((t :inherit shadow :slant italic))
  "Face for the types `shanks-edit-type-hints-mode' shows."
  :group 'shanks)

(defvar-local shanks-edit--hints nil "The overlays showing inferred types.")

(define-minor-mode shanks-edit-type-hints-mode
  "Show the types the checker infers for local variables declared
without one: after `let n = xs.size()', `: USize val'."
  :lighter nil
  (if shanks-edit-type-hints-mode
      (shanks-edit--update-hints (shanks-edit-analysis))
    (mapc #'delete-overlay shanks-edit--hints)
    (setq shanks-edit--hints nil)))

(defun shanks-edit--update-hints (analysis)
  "Show ANALYSIS's inferred types, if `shanks-edit-type-hints-mode' is on.
With no types (the text doesn't parse), leave the old ones."
  (when (and shanks-edit-type-hints-mode (shanks-edit-analysis-types analysis))
    (mapc #'delete-overlay shanks-edit--hints)
    (setq shanks-edit--hints nil)
    (maphash
     (lambda (node span)
       (shanks-case node
         (((let var) _ nil)
          (let ((type (shanks-edit--type-of analysis node)))
            (when (and type (<= (cdr span) (point-max)))
              (let ((o (make-overlay (cdr span) (cdr span) nil t)))
                (overlay-put o 'after-string
                             (propertize (concat ": " (shanks-edit--type-string type))
                                         'face 'shanks-edit-type-hint))
                (overlay-put o 'evaporate nil)
                (push o shanks-edit--hints)))))))
     (shanks-edit-analysis-spans analysis))))

;;; Why is this an error?

(defun shanks-edit-explain-error (&optional pos)
  "Explain the error at POS (point, interactively) by the checker's rules.
For a subtyping error, show which rules could apply and which of their
premises fail, in the notation of the rules page (`shanks-rules-html')."
  (interactive)
  (let* ((pos (or pos (point)))
         (line (line-number-at-pos pos))
         (analysis (shanks-edit-analysis))
         (errors (cl-remove-if-not (lambda (e) (eql (car e) line))
                                   (shanks-edit-analysis-errors analysis)))
         (traces (shanks-edit-analysis-traces analysis)))
    (cond
     ((not (shanks-edit-analysis-module analysis))
      (message "This buffer doesn't parse, so it can't be checked"))
     ((null errors) (message "The checker finds no error on this line"))
     (t
      (with-help-window "*Shanks explanation*"
        (with-current-buffer standard-output
          (dolist (e errors)
            (insert (format "Line %d: %s\n\n" (car e) (cadr e)))
            (let ((explanation (and traces (gethash e traces))))
              (if explanation
                  (insert (shanks-check-explanation-text explanation) "\n\n")
                (insert "  (This error isn't explained by the rules yet.)\n\n"))))))))))

;;; Turning it on

(defun shanks-edit-setup ()
  "Turn on Shanks's editing help in the current buffer."
  (setq-local imenu-create-index-function #'shanks-edit-imenu-index)
  (add-hook 'flymake-diagnostic-functions #'shanks-edit-flymake nil t)
  ;; Before the global defaults (etags); these give way to Eglot.
  (add-hook 'xref-backend-functions #'shanks-edit-xref-backend -10 t)
  (add-hook 'eldoc-documentation-functions #'shanks-edit-eldoc -10 t)
  (add-hook 'completion-at-point-functions #'shanks-edit-completion-at-point 90 t)
  (eldoc-mode 1)
  (when (and buffer-file-name (fboundp 'flymake-mode)) (flymake-mode 1)))

(defun shanks-edit-teardown ()
  (remove-hook 'flymake-diagnostic-functions #'shanks-edit-flymake t)
  (remove-hook 'xref-backend-functions #'shanks-edit-xref-backend t)
  (remove-hook 'eldoc-documentation-functions #'shanks-edit-eldoc t)
  (remove-hook 'completion-at-point-functions #'shanks-edit-completion-at-point t)
  (kill-local-variable 'imenu-create-index-function))

(provide 'shanks-edit)

;;; shanks-edit.el ends here
