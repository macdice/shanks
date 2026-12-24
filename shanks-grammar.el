;;; shanks-grammar.el --- ponyc's parser, driven by its grammar file  -*- lexical-binding: t -*-

;;; Commentary:

;; Pony's grammar is pony-0.78.2.grammar, beside this file: ponyc's lexer
;; tables and parser productions, made from its lexer.c and parser.c and
;; shared with the other checkers that read them (schanks, hoof).  This
;; file reads it, when it is compiled, and parses with it as ponyc's
;; parser does (src/libponyc/ast/parserapi.c), item for item:
;;
;;   - the lexer (shanks-lexer.el) takes its keywords, symbols and the
;;     symbols that differ at the start of a line from the file's tables;
;;   - `shanks-grammar-parse' interprets the productions over its tokens,
;;     building ponyc's own tree: `shanks-pn' nodes, each a TK_ kind with
;;     its children in ponyc's order, its token's value, line and
;;     position, and flags such as AST_FLAG_IN_PARENS;
;;   - its syntax errors are ponyc's: "expected X after Y", "unterminated
;;     X", from the descriptions in the file.
;;
;; Turning that tree into Shanks's own is shanks-parser.el's work.

;;; Code:

(require 'cl-lib)

(eval-and-compile
  (defun shanks-grammar--read-file (file)
    "The forms of FILE, a .grammar (or .rules) file, in order."
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (goto-char (point-min))
      (let ((forms nil))
        (condition-case nil
            (while t (push (read (current-buffer)) forms))
          (end-of-file nil))
        (nreverse forms))))

  (defconst shanks-grammar-file-name "spec/pony-0.78.2/pony-0.78.2.grammar"
    "The grammar Shanks parses with, in the shared specification beside its
Lisp.")

  (defun shanks-grammar--source-file ()
    "Where the grammar file is, as this file is loaded or compiled."
    (expand-file-name shanks-grammar-file-name
                      (file-name-directory
                       (or (bound-and-true-p byte-compile-current-file)
                           load-file-name buffer-file-name default-directory)))))

(defconst shanks-grammar
  (eval-when-compile (shanks-grammar--read-file (shanks-grammar--source-file)))
  "The forms of pony-0.78.2.grammar, read when this file was compiled.")

(defun shanks-grammar--section (name)
  "The entries of the grammar's section (NAME ENTRY...)."
  (cdr (assq name shanks-grammar)))

;;; The tables

(defconst shanks-grammar-symbols (shanks-grammar--section 'symbols)
  "Punctuation and operators: (TK TEXT), as ponyc's lexer lists them.")

(defconst shanks-grammar-keywords (shanks-grammar--section 'keywords)
  "Words: (TK TEXT).")

(defconst shanks-grammar-newline-tokens (shanks-grammar--section 'newline-tokens)
  "(TK NEW): TK, first on its line, is lexed as NEW.")

(defconst shanks-grammar-abstract (shanks-grammar--section 'abstract)
  "Node kinds that aren't lexed: (TK NAME).")

(defconst shanks-grammar-productions
  (let ((h (make-hash-table :test 'eq)))
    (dolist (form shanks-grammar h)
      (when (eq (car-safe form) 'production)
        (puthash (nth 1 form) (cons (nth 2 form) (nthcdr 3 form)) h))))
  "Each production's name to (DOC ITEM...).")

(defconst shanks-grammar-start (cadr (assq 'start shanks-grammar))
  "The production a file is parsed as.")

(defconst shanks-grammar-start-desc (nth 2 (assq 'start shanks-grammar))
  "What to call a file in an error if none is found.")

(defconst shanks-grammar-lexed-symbols
  (let ((seen nil) (texts nil))
    (dolist (s shanks-grammar-symbols (nreverse texts))
      (unless (member (nth 1 s) seen)
        (push (nth 1 s) seen)
        (push (nth 1 s) texts))))
  "The texts the lexer takes as symbols, longest first where one begins
another: the first entry for each text, in the file's order.")

(defconst shanks-grammar-lexed-keywords
  (mapcar #'cadr shanks-grammar-keywords)
  "The words the lexer takes as keywords.")

(defun shanks-grammar--text-of (tk)
  "The text ponyc prints for the token kind TK, or nil."
  (cadr (or (assq tk shanks-grammar-symbols) (assq tk shanks-grammar-keywords)
            (assq tk shanks-grammar-abstract))))

(defconst shanks-grammar--descs
  '((TK_EOF . "EOF") (TK_ID . "id") (TK_STRING . "string literal")
    (TK_INT . "int literal") (TK_FLOAT . "float literal")
    (TK_TRUE . "true literal") (TK_FALSE . "false literal"))
  "ponyc's token_id_desc for the kinds it names otherwise.")

(defun shanks-grammar-tk-desc (tk)
  "ponyc's description of the token kind TK (token_id_desc)."
  (or (cdr (assq tk shanks-grammar--descs)) (shanks-grammar--text-of tk) "UNKOWN"))

(defconst shanks-grammar--kinds
  (let ((h (make-hash-table :test 'eq)))
    (dolist (s (append shanks-grammar-keywords shanks-grammar-symbols))
      (let ((sym (intern (nth 1 s))))
        (unless (gethash sym h) (puthash sym (car s) h))))
    (dolist (nt shanks-grammar-newline-tokens)
      ;; The lexer's name for the start-of-line form: LPAREN_NEW for
      ;; TK_LPAREN_NEW.
      (puthash (intern (substring (symbol-name (nth 1 nt)) 3)) (nth 1 nt) h))
    (puthash :id 'TK_ID h) (puthash :int 'TK_INT h) (puthash :float 'TK_FLOAT h)
    (puthash :string 'TK_STRING h) (puthash :eof 'TK_EOF h)
    h)
  "The token kind (TK_...) of each type of token the lexer makes.")

;;; Which tokens can begin a production
;;
;; A rule can't be found when the token before it can't begin it; then
;; trying it does nothing but set its caller's builder, if it sets one
;; first (as an infix rule does).  So the parser skips it at once.

(defun shanks-grammar--first-items (items firsts)
  "(IDS . NULLABLE) for ITEMS, given FIRSTS for the productions so far."
  (let ((ids nil) (nullable t))
    (while (and items nullable)
      (let ((item (car items)))
        (pcase item
          ((or `(token ,_ . ,tks) `(skip ,_ . ,tks) `(terminate ,_ . ,tks))
           (setq ids (append tks ids) nullable nil))
          (`(rule ,_ . ,names)
           (let ((n nil))
             (dolist (name names)
               (let ((f (gethash name firsts)))
                 (setq ids (append (car f) ids))
                 (when (cdr f) (setq n t))))
             (setq nullable n)))
          ((or `(seq ,_ . ,names) `(seq-stop-after ,_ ,names ,_) `(annotate . ,names))
           (dolist (name names) (setq ids (append (car (gethash name firsts)) ids))))
          (`(if ,tk . ,_) (unless (eq tk 'TK_NEWLINE) (push tk ids)))
          (`(while ,tk . ,_) (push tk ids))
          (`(if-else ,tk ,then ,else)
           (let ((a (shanks-grammar--first-items then firsts))
                 (b (shanks-grammar--first-items else firsts)))
             (unless (eq tk 'TK_NEWLINE) (push tk ids))
             (setq ids (append (car a) (car b) ids))
             (setq nullable (or (cdr a) (cdr b)))))
          ((or `(opt ,inner) `(opt-default ,_ ,inner) `(opt-none ,inner))
           (setq ids (append (car (shanks-grammar--first-items (list inner) firsts)) ids)))))
      (setq items (cdr items)))
    (cons (delete-dups ids) nullable)))

(defconst shanks-grammar--firsts
  (let ((firsts (make-hash-table :test 'eq)) (changed t))
    (maphash (lambda (name _) (puthash name (cons nil nil) firsts)) shanks-grammar-productions)
    (while changed
      (setq changed nil)
      (maphash (lambda (name prod)
                 (let ((f (shanks-grammar--first-items (cdr prod) firsts)))
                   (unless (and (equal (length (car f)) (length (car (gethash name firsts))))
                                (eq (cdr f) (cdr (gethash name firsts))))
                     (puthash name f firsts)
                     (setq changed t))))
               shanks-grammar-productions))
    firsts)
  "Each production's (IDS . NULLABLE): the token kinds that can begin
it, and whether it can match nothing.")

(defconst shanks-grammar--skip
  (let ((h (make-hash-table :test 'eq)))
    (maphash (lambda (name prod)
               (let ((f (gethash name shanks-grammar--firsts)))
                 (unless (cdr f)
                   (let ((ids (make-hash-table :test 'eq)))
                     (dolist (id (car f)) (puthash id t ids))
                     ;; The tokens that can begin it, and the builder it
                     ;; sets before its first token, if any.
                     (puthash name (cons ids (cl-some (lambda (item)
                                                        (and (eq (car-safe item) 'build) (cadr item)))
                                                      (cl-loop for item in (cdr prod)
                                                               until (memq (car-safe item)
                                                                           '(token skip terminate rule seq if while if-else opt opt-default opt-none annotate seq-stop-after))
                                                               collect item)))
                              h)))))
             shanks-grammar-productions)
    h)
  "For each production that can't match nothing: (IDS . BUILDER).")

;;; The tree

(cl-defstruct (shanks-pn (:constructor shanks-pn--make)
                         (:constructor shanks-pn--new (id value line beg end))
                         (:copier nil))
  "A node of ponyc's tree."
  id            ; TK_... (as ponyc's ast_id)
  value         ; the token's value: a name, number or string
  line          ; its line
  beg end       ; the buffer positions of its token
  flags         ; AST_FLAG_... symbols
  kids          ; its children, in order
  ann           ; its annotation (TK_ANNOTATION), if any
  span          ; (FIRST-TOKEN . LAST-TOKEN) indexes of the rule that made it
  outer         ; for one in parentheses, the same, of the rule that took them in
  tok)          ; the index of its token, or nil

(defun shanks-grammar-child (node i)
  "Child I of NODE, from 0, or nil."
  (nth i (shanks-pn-kids node)))

(defun shanks-grammar-flag-p (node flag)
  (memq flag (shanks-pn-flags node)))

;;; The parser
;;
;; As parserapi.c, with its names.  A rule returns a node, nil (found,
;; building nothing), :notfound or :error; an item returns :ok, or what
;; its rule should return at once.

(defvar shanks-grammar-skip-by-first t
  "Whether to skip a rule at once when the token can't begin it.  The
tree is the same either way; nil is for testing that.")

(defvar shanks-grammar--toks nil "The token vector being parsed.")
(defvar shanks-grammar--kinds-vec nil "The token kinds of the tokens.")
(defvar shanks-grammar--pos 0 "The index of the current token.")
(defvar shanks-grammar--last-matched nil
  "parser->last_matched: a description, or the index of the token.")
(defvar shanks-grammar--next-flags nil "parser->next_flags.")
(defvar shanks-grammar--failed nil "parser->failed.")
(defvar shanks-grammar--errors nil "The syntax errors so far, newest first: (LINE MESSAGE).")
(defvar shanks-grammar--found nil "out_found of the last token or rule set.")

(cl-defstruct (shanks-grammar--state (:constructor shanks-grammar--state-make (name desc))
                                     (:copier nil))
  name desc ast last restart (deflt 'TK_LEX_ERROR) matched
  deferred deferred-id deferred-tok)

(defsubst shanks-grammar--tok (&optional i)
  (aref shanks-grammar--toks (min (or i shanks-grammar--pos) (1- (length shanks-grammar--toks)))))

(defsubst shanks-grammar--id ()
  (aref shanks-grammar--kinds-vec (min shanks-grammar--pos (1- (length shanks-grammar--kinds-vec)))))

(defun shanks-grammar--line (&optional i)
  "The line ponyc gives the token I: for EOF, the token before's."
  (let ((i (min (or i shanks-grammar--pos) (1- (length shanks-grammar--toks)))))
    (if (and (eq (aref shanks-grammar--kinds-vec i) 'TK_EOF) (> i 0))
        (aref (aref shanks-grammar--toks (1- i)) 2)
      (aref (aref shanks-grammar--toks i) 2))))

(defun shanks-grammar--print (i)
  "ponyc's token_print of the token I."
  (let ((tok (shanks-grammar--tok i)) (kind (aref shanks-grammar--kinds-vec i)))
    (pcase kind
      ('TK_EOF "EOF")
      ((or 'TK_ID 'TK_STRING) (format "%s" (aref tok 1)))
      ('TK_INT (format "%d" (aref tok 1)))
      ('TK_FLOAT (let ((s (format "%g" (aref tok 1))))
                   (if (string-match-p "[.e]" s) s (concat s ".0"))))
      (_ (or (shanks-grammar--text-of kind) (format "%s" (aref tok 1)))))))

(defun shanks-grammar--node (i id &optional value)
  "A new node ID at the position of the token I."
  (let ((tok (shanks-grammar--tok i)))
    (shanks-pn--new id value (shanks-grammar--line i) (aref tok 4) (aref tok 5))))

(defun shanks-grammar--consume (make)
  "Take the current token, as a node if MAKE (consume_token)."
  (let ((i shanks-grammar--pos))
    (setq shanks-grammar--pos (1+ i))
    (when make
      (let ((node (shanks-grammar--node i (aref shanks-grammar--kinds-vec i)
                                        (aref (shanks-grammar--tok i) 1))))
        (setf (shanks-pn-flags node) shanks-grammar--next-flags
              (shanks-pn-tok node) i)
        (setq shanks-grammar--next-flags nil)
        node))))

(defun shanks-grammar--error (line fmt &rest args)
  (push (list line (apply #'format fmt args)) shanks-grammar--errors))

(defun shanks-grammar--syntax-error (expected ast terminating)
  (cond ((null shanks-grammar--last-matched)
         (shanks-grammar--error (shanks-grammar--line) "no code found"))
        ((null terminating)
         (shanks-grammar--error (shanks-grammar--line) "expected %s after %s"
                                expected (if (integerp shanks-grammar--last-matched)
                                             (shanks-grammar--print shanks-grammar--last-matched)
                                           shanks-grammar--last-matched)))
        (t (shanks-grammar--error (if ast (shanks-pn-line ast) (shanks-grammar--line))
                                  "unterminated %s" terminating))))

(defun shanks-grammar--add-default (st new)
  "default_builder."
  (if (eq (shanks-pn-id new) 'TK_FLATTEN)
      (dolist (kid (shanks-pn-kids new)) (shanks-grammar--add-default st kid))
    (let ((ast (shanks-grammar--state-ast st)))
      (setf (shanks-pn-kids ast) (nconc (shanks-pn-kids ast) (list new))))
    (setf (shanks-grammar--state-last st) new)))

(defun shanks-grammar--build (st new build)
  (pcase build
    ('default (shanks-grammar--add-default st new))
    ('infix (push (shanks-grammar--state-ast st) (shanks-pn-kids new))
            (setf (shanks-grammar--state-ast st) new (shanks-grammar--state-last st) nil))
    ('infix-reverse (setf (shanks-pn-kids new) (nconc (shanks-pn-kids new)
                                                      (list (shanks-grammar--state-ast st))))
                    (setf (shanks-grammar--state-ast st) new))
    ('annotation (setf (shanks-pn-ann (shanks-grammar--state-ast st)) new))))

(defun shanks-grammar--process-deferred (st)
  (when (shanks-grammar--state-deferred st)
    (setf (shanks-grammar--state-ast st)
          (shanks-grammar--node (shanks-grammar--state-deferred-tok st)
                                (shanks-grammar--state-deferred-id st))
          (shanks-grammar--state-deferred st) nil)))

(defun shanks-grammar--add (st new build)
  "add_ast."
  (shanks-grammar--process-deferred st)
  (if (null (shanks-grammar--state-ast st))
      (setf (shanks-grammar--state-ast st) new (shanks-grammar--state-last st) nil)
    (shanks-grammar--build st new build)))

(defun shanks-grammar--add-deferrable (st id tok)
  "add_deferrable_ast: a node ID at the token TOK (an index), or the current one."
  (let ((tok (or tok shanks-grammar--pos)))
    (if (and (not (shanks-grammar--state-matched st)) (null (shanks-grammar--state-ast st))
             (not (shanks-grammar--state-deferred st)))
        (setf (shanks-grammar--state-deferred st) t
              (shanks-grammar--state-deferred-id st) id
              (shanks-grammar--state-deferred-tok st) tok)
      (shanks-grammar--add st (shanks-grammar--node tok id) 'default))))

(defun shanks-grammar--ditch-restart (st)
  (let ((restart (shanks-grammar--state-restart st)))
    (while (not (memq (shanks-grammar--id) restart))
      (setq shanks-grammar--pos (1+ shanks-grammar--pos)))))

(defun shanks-grammar--propagate-error (st)
  (setf (shanks-grammar--state-ast st) nil)
  (setq shanks-grammar--failed t)
  (if (null (shanks-grammar--state-restart st))
      :error
    (shanks-grammar--ditch-restart st)
    nil))

(defun shanks-grammar--found (st new build)
  "handle_found."
  (setq shanks-grammar--found t)
  (setf (shanks-grammar--state-matched st) t)
  (when new (shanks-grammar--add st new build))
  (setf (shanks-grammar--state-deflt st) 'TK_LEX_ERROR)
  :ok)

(defun shanks-grammar--not-found (st desc terminating)
  "handle_not_found."
  (setq shanks-grammar--found nil)
  (let ((deflt (shanks-grammar--state-deflt st)))
    (cond
     ((not (eq deflt 'TK_LEX_ERROR))
      (unless (eq deflt 'TK_EOF)
        (shanks-grammar--add-deferrable st deflt (max 0 (1- shanks-grammar--pos))))
      (setf (shanks-grammar--state-deflt st) 'TK_LEX_ERROR)
      :ok)
     ((not (shanks-grammar--state-matched st))
      (setf (shanks-grammar--state-ast st) nil)
      :notfound)
     (t
      (shanks-grammar--syntax-error desc (shanks-grammar--state-ast st) terminating)
      (setq shanks-grammar--failed t)
      (setf (shanks-grammar--state-ast st) nil)
      (if (null (shanks-grammar--state-restart st))
          :error
        (shanks-grammar--ditch-restart st)
        nil)))))

(defun shanks-grammar--token-set (st desc terminating ids make)
  "parse_token_set."
  (let ((id (shanks-grammar--id)))
    (unless desc (setq desc (shanks-grammar-tk-desc (car ids))))
    (cond
     ((memq 'TK_NEWLINE ids)
      ;; TK_NEWLINE is the only one in its set, as the grammar has it.
      (setq shanks-grammar--found (aref (shanks-grammar--tok) 3))
      (setf (shanks-grammar--state-deflt st) 'TK_LEX_ERROR)
      :ok)
     ((memq id ids)
      ;; The token's index: printed only for an error.
      (setq shanks-grammar--last-matched shanks-grammar--pos)
      (shanks-grammar--found st (shanks-grammar--consume make) 'default))
     (t (shanks-grammar--not-found st desc terminating)))))

(defun shanks-grammar--rule-set (st desc names annotate)
  "parse_rule_set."
  (let ((cell (list (if annotate 'annotation 'default)))
        (result nil))
    (while (and names (null result))
      (let ((r (shanks-grammar--rule (car names) desc cell)))
        (cond ((eq r :error) (setq result (list (shanks-grammar--propagate-error st))))
              ((not (eq r :notfound))
               (setq shanks-grammar--last-matched desc)
               (setq result (list (shanks-grammar--found st r (car cell))))))
        (setq names (cdr names))))
    (if result (car result)
      (shanks-grammar--not-found st desc nil))))

;; Each production's items are compiled, once, into closures of
;; (STATE CELL) that return :ok or what the rule should return.

(defun shanks-grammar--compile-items (items)
  "A closure running ITEMS in turn."
  (let ((fns (vconcat (mapcar #'shanks-grammar--compile-item items))))
    (pcase (length fns)
      (0 (lambda (_st _cell) :ok))
      (1 (aref fns 0))
      (_ (lambda (st cell)
           (let ((r :ok) (i 0) (n (length fns)))
             (while (and (< i n) (eq r :ok))
               (setq r (funcall (aref fns i) st cell))
               (setq i (1+ i)))
             r))))))

(defun shanks-grammar--set-deflt (st d) (setf (shanks-grammar--state-deflt st) d))

(defun shanks-grammar--compile-item (item)
  (pcase item
    (`(node ,id) (lambda (st _cell) (shanks-grammar--add-deferrable st id nil) :ok))
    (`(token ,desc . ,ids) (lambda (st _cell) (shanks-grammar--token-set st desc nil ids t)))
    (`(skip ,desc . ,ids) (lambda (st _cell) (shanks-grammar--token-set st desc nil ids nil)))
    (`(terminate ,desc . ,ids) (lambda (st _cell) (shanks-grammar--token-set st nil desc ids nil)))
    (`(rule ,desc . ,names) (lambda (st _cell) (shanks-grammar--rule-set st desc names nil)))
    (`(seq ,desc . ,names)
     (lambda (st _cell)
       (let ((r :ok) (go t))
         (while (and go (eq r :ok))
           (shanks-grammar--set-deflt st 'TK_EOF)
           (setq r (shanks-grammar--rule-set st desc names nil))
           (setq go shanks-grammar--found))
         r)))
    (`(seq-stop-after ,desc ,names ,stops)
     (lambda (st _cell)
       (let ((r :ok) (go t))
         (while (and go (eq r :ok)
                     (not (let ((last (shanks-grammar--state-last st)))
                            (and last (memq (shanks-pn-id last) stops)))))
           (shanks-grammar--set-deflt st 'TK_EOF)
           (setq r (shanks-grammar--rule-set st desc names nil))
           (setq go shanks-grammar--found))
         r)))
    (`(if ,id . ,body)
     (let ((body (shanks-grammar--compile-items body)) (desc (shanks-grammar-tk-desc id)) (ids (list id)))
       (lambda (st cell)
         (shanks-grammar--set-deflt st 'TK_NONE)
         (let ((r (shanks-grammar--token-set st desc nil ids nil)))
           (cond ((not (eq r :ok)) r)
                 (shanks-grammar--found (funcall body st cell))
                 (t :ok))))))
    (`(if-else ,id ,then ,else)
     (let ((then (shanks-grammar--compile-items then)) (else (shanks-grammar--compile-items else))
           (desc (shanks-grammar-tk-desc id)) (ids (list id)))
       (lambda (st cell)
         (shanks-grammar--set-deflt st 'TK_EOF)
         (let ((r (shanks-grammar--token-set st desc nil ids nil)))
           (cond ((not (eq r :ok)) r)
                 (shanks-grammar--found (funcall then st cell))
                 (t (funcall else st cell)))))))
    (`(while ,id . ,body)
     (let ((body (shanks-grammar--compile-items body)) (desc (shanks-grammar-tk-desc id)) (ids (list id)))
       (lambda (st cell)
         (let ((r :ok) (go t))
           (while (and go (eq r :ok))
             (shanks-grammar--set-deflt st 'TK_EOF)
             (setq r (shanks-grammar--token-set st desc nil ids nil))
             (when (eq r :ok)
               (if shanks-grammar--found
                   (setq r (funcall body st cell))
                 (setq go nil))))
           r))))
    (`(opt ,inner) (let ((inner (shanks-grammar--compile-item inner)))
                     (lambda (st cell) (shanks-grammar--set-deflt st 'TK_NONE) (funcall inner st cell))))
    (`(opt-default ,id ,inner) (let ((inner (shanks-grammar--compile-item inner)))
                                 (lambda (st cell) (shanks-grammar--set-deflt st id) (funcall inner st cell))))
    (`(opt-none ,inner) (let ((inner (shanks-grammar--compile-item inner)))
                          (lambda (st cell) (shanks-grammar--set-deflt st 'TK_EOF) (funcall inner st cell))))
    (`(annotate ,name)
     (let ((names (list name)))
       (lambda (st _cell)
         (shanks-grammar--set-deflt st 'TK_EOF)
         (shanks-grammar--rule-set st "annotations" names t))))
    (`(map-id ,from ,to)
     (lambda (st _cell)
       (let ((ast (shanks-grammar--state-ast st)))
         (when (and ast (eq (shanks-pn-id ast) from)) (setf (shanks-pn-id ast) to)))
       :ok))
    (`(reorder . ,order)
     (lambda (st _cell)
       (let* ((ast (shanks-grammar--state-ast st))
              (kids (vconcat (shanks-pn-kids ast))))
         (setf (shanks-pn-kids ast) (mapcar (lambda (i) (aref kids i)) order)
               (shanks-grammar--state-last st) nil))
       :ok))
    (`(build ,how) (lambda (_st cell) (setcar cell how) :ok))
    (`(wrap ,i ,id)
     (lambda (st _cell)
       (let* ((ast (shanks-grammar--state-ast st)) (kid (nth i (shanks-pn-kids ast)))
              (wrapper (shanks-pn--make :id id :line (shanks-pn-line kid) :beg (shanks-pn-beg kid)
                                        :end (shanks-pn-end kid) :kids (list kid))))
         (setf (nth i (shanks-pn-kids ast)) wrapper))
       :ok))
    (`(unwrap ,i ,id)
     (lambda (st _cell)
       (let* ((ast (shanks-grammar--state-ast st)) (kid (nth i (shanks-pn-kids ast))))
         (when (eq (shanks-pn-id kid) id)
           (setf (nth i (shanks-pn-kids ast)) (car (shanks-pn-kids kid)))))
       :ok))
    (`(scope) (lambda (_st _cell) :ok))
    (`(set-flag ,flag)
     (lambda (st _cell)
       (let ((ast (shanks-grammar--state-ast st)))
         (when ast (cl-pushnew flag (shanks-pn-flags ast))))
       :ok))
    (`(set-child-flag ,i ,flag)
     (lambda (st _cell)
       (let ((kid (nth i (shanks-pn-kids (shanks-grammar--state-ast st)))))
         (when kid (cl-pushnew flag (shanks-pn-flags kid))))
       :ok))
    (`(next-flags . ,flags) (lambda (_st _cell) (setq shanks-grammar--next-flags (copy-sequence flags)) :ok))
    (`(restart . ,ids)
     (let ((ids (append ids '(TK_EOF))))
       (lambda (st _cell) (setf (shanks-grammar--state-restart st) ids) :ok)))
    (_ (error "Unknown grammar item %S" item))))

(defvar shanks-grammar--compiled
  (let ((h (make-hash-table :test 'eq)))
    (maphash (lambda (name prod) (puthash name (shanks-grammar--compile-items (cdr prod)) h))
             shanks-grammar-productions)
    h)
  "Each production's items, compiled.")

(defun shanks-grammar--rule (name desc cell)
  "The production NAME, as a rule asked for as DESC; CELL holds the
builder its caller should use (*out_builder)."
  (let ((skip (and shanks-grammar-skip-by-first (gethash name shanks-grammar--skip))))
    (if (and skip (not (gethash (shanks-grammar--id) (car skip))))
        (progn (when (cdr skip) (setcar cell (cdr skip)))
               :notfound)
      (shanks-grammar--rule-1 name desc cell))))

(defun shanks-grammar--rule-1 (name desc cell)
  (let* ((fn (or (gethash name shanks-grammar--compiled)
                 (error "No production %s in the grammar" name)))
         (st (shanks-grammar--state-make name desc))
         (start shanks-grammar--pos)
         (r (funcall fn st cell)))
    (if (not (eq r :ok))
        r
      ;; parse_rule_complete
      (shanks-grammar--process-deferred st)
      (let ((ast (shanks-grammar--state-ast st)))
        (when (and ast (> shanks-grammar--pos start))
          (cond ((null (shanks-pn-span ast))
                 (setf (shanks-pn-span ast) (cons start (1- shanks-grammar--pos))))
                ((shanks-grammar-flag-p ast 'AST_FLAG_IN_PARENS)
                 (setf (shanks-pn-outer ast) (cons start (1- shanks-grammar--pos))))))
        (cond
         ((null (shanks-grammar--state-restart st)) ast)
         ((memq (shanks-grammar--id) (shanks-grammar--state-restart st)) ast)
         (t
          (shanks-grammar--error (shanks-grammar--line) "unexpected token %s after %s"
                                 (shanks-grammar--print shanks-grammar--pos) desc)
          (setq shanks-grammar--failed t)
          (shanks-grammar--ditch-restart st)
          nil))))))

(defun shanks-grammar-parse (tokens &optional start expected)
  "Parse TOKENS (from shanks-lexer.el) as the production START (the
grammar's start, by default), as ponyc does.  Return (TREE . ERRORS):
the tree, or nil if there were errors, and the errors, each (LINE
MESSAGE), in order.  EXPECTED describes what a file holds, for an
error at its start."
  (let* ((shanks-grammar--toks tokens)
         (shanks-grammar--kinds-vec
          (vconcat (mapcar (lambda (tok)
                             (or (gethash (aref tok 0) shanks-grammar--kinds)
                                 (error "No token kind for %S" (aref tok 0))))
                           tokens)))
         (shanks-grammar--pos 0)
         (shanks-grammar--last-matched nil)
         (shanks-grammar--next-flags nil)
         (shanks-grammar--failed nil)
         (shanks-grammar--errors nil)
         (shanks-grammar--found nil)
         (expected (or expected shanks-grammar-start-desc))
         (ast (shanks-grammar--rule (or start shanks-grammar-start) expected (list 'default))))
    (when (eq ast :error) (setq ast nil))
    (when (eq ast :notfound)
      (shanks-grammar--syntax-error expected nil nil)
      (setq ast nil))
    (cons (and (not shanks-grammar--failed) (null shanks-grammar--errors) ast)
          (reverse shanks-grammar--errors))))

(provide 'shanks-grammar)

;;; shanks-grammar.el ends here
