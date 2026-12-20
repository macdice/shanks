;;; shanks-grammar.el --- Grammars as s-expressions, compiled to parsers  -*- lexical-binding: t -*-

;;; Commentary:

;; A grammar is written in an s-expression form of EBNF, close to the
;; way ponyc's parser.c and the pony.g it exports write Pony's grammar,
;; and compiled by macros into a recursive-descent parser:
;;
;;   (shanks-defgrammar pony
;;     (param "parameter"
;;       ID@name ":" type@type ["=" infix@default]
;;       => (list (intern name) type default))
;;     ...)
;;
;; A rule is a name, an optional description (used in error messages,
;; "expected a parameter"), the elements it is made of, and after `=>'
;; a Lisp expression for its value.  A rule may take arguments, written
;; ((NAME ARG...) ...), and is then used as (NAME EXPR...).
;;
;; Elements:
;;
;;   "text"         a token: a keyword or a symbol such as "(" or "=>"
;;   ID INT ...     a class of tokens, in capitals (see `shanks-grammar-classes')
;;   rule           another rule; (rule EXPR...) one that takes arguments
;;   [E...]         optional: E... or nothing
;;   (* E...)       any number of E..., (+ E...) at least one
;;   A | B | C      the first of the alternatives that applies.  As in
;;                  BNF, `|' binds loosest: "a b | c d" is a choice
;;                  between "a b" and "c d".  It works in a rule's body
;;                  and inside [...], (* ...) and (...); a parenthesised
;;                  group with a `|' in it is always a choice
;;   E@var          E, its value kept in var; E@+var appends it to the
;;                  list in var.  After a group, (A | B)@var does the
;;                  same, as do (@ var E) and (@+ var E)
;;   (if EXPR)      applies only if EXPR is true; consumes nothing
;;   (do EXPR...)   evaluates EXPR, for its effect; always applies
;;
;; Internally a choice is (| A B C), and a sequence that is one
;; alternative (and E...); both may be written so too.
;;
;; Like ponyc's parser, the parser looks one token ahead: an
;; alternative is chosen by whether its first element applies, and
;; once a rule has begun, an element it requires that is missing is a
;; syntax error ("expected ...").  There is no backtracking.
;;
;; The parser reads tokens through the functions a grammar names with
;; :peek, :next and :error, so this file knows nothing of Pony.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)

(defconst shanks-grammar-nomatch (make-symbol "nomatch")
  "What a rule's function returns when its first element doesn't apply.")

(defvar shanks-grammar--rules nil "The rules of the grammar being compiled.")
(defvar shanks-grammar--opts nil "Its options: :peek :next :error :prefix :classes.")

(defun shanks-grammar--opt (key) (plist-get shanks-grammar--opts key))

(defun shanks-grammar--fn (rule)
  (intern (format "%s%s" (shanks-grammar--opt :prefix) rule)))

(defun shanks-grammar--split-rule (rule)
  "RULE as (NAME ARGS DESC ELEMENTS RESULT)."
  (let* ((head (car rule))
         (name (if (consp head) (car head) head))
         (args (if (consp head) (cdr head) nil))
         (body (cdr rule))
         (desc (and (stringp (car body)) (pop body)))
         (body (remq :inline body))
         (arrow (cl-position '=> body))
         (elements (shanks-grammar--merge-suffixes (if arrow (cl-subseq body 0 arrow) body)))
         (result (and arrow (nth (1+ arrow) body))))
    (list name args desc elements result arrow)))

(defun shanks-grammar--inline-p (rule)
  "Whether RULE is marked :inline, like ponyc's PRINT_INLINE(): a rule
that ponyc's grammar printer writes out where it is used."
  (let ((body (cdr rule)))
    (memq :inline (if (stringp (car body)) (cdr body) body))))

(defun shanks-grammar--rule-p (sym)
  (assq sym (mapcar (lambda (r) (cons (let ((h (car r))) (if (consp h) (car h) h)) r))
                    shanks-grammar--rules)))

(defun shanks-grammar--check-arity (rule n)
  "Signal an error unless RULE takes N arguments.
This catches a choice written without its bars, (a b) for (a | b),
which would otherwise read as a call of a with the argument b."
  (let* ((head (car (cdr (shanks-grammar--rule-p rule))))
         (arity (if (consp head) (length (cdr head)) 0)))
    (unless (= n arity)
      (error "Grammar rule %s takes %d argument%s, but is given %d%s"
             rule arity (if (= arity 1) "" "s") n
             (if (> n arity) " (is this a choice missing its `|'?)" "")))))

(defun shanks-grammar--parse-binding (sym)
  "SYM as (ELEMENT VAR APPEND) if it is written E@var or E@+var."
  (let ((name (symbol-name sym)))
    (when (string-match "\\`\\([^@]+\\)@\\(\\+?\\)\\([^@]+\\)\\'" name)
      (list (intern (match-string 1 name))
            (intern (match-string 3 name))
            (string= (match-string 2 name) "+")))))

(defun shanks-grammar--merge-suffixes (elements)
  "ELEMENTS in the form the compiler works on.
Each E followed by a symbol @var (or @+var) becomes (@ var E): Lisp
reads (A | B)@var as a list and then a symbol.  And if bare `|'
symbols separate ELEMENTS into alternatives, the result is a single
\(| ALT...), each alternative of several elements an (and ...)."
  (let ((out nil))
    (dolist (e elements)
      (if (and (symbolp e) out (not (eq e '|))
               (string-match "\\`@\\(\\+?\\)\\(.+\\)\\'" (symbol-name e)))
          (setcar out (list (if (string= (match-string 1 (symbol-name e)) "+") '@+ '@)
                            (intern (match-string 2 (symbol-name e)))
                            (car out)))
        (push (shanks-grammar--deep-merge e) out)))
    (shanks-grammar--split-choices (nreverse out))))

(defun shanks-grammar--split-choices (elements)
  "ELEMENTS, or if `|' separates them, a list of one (| ALT...)."
  (if (not (memq '| elements))
      elements
    (let ((groups nil) (current nil))
      (dolist (e elements)
        (if (eq e '|)
            (progn (push (nreverse current) groups) (setq current nil))
          (push e current)))
      (push (nreverse current) groups)
      (when (memq nil groups)
        (error "Empty alternative in grammar: %S" elements))
      (list (cons '| (mapcar (lambda (g) (if (cdr g) (cons 'and g) (car g)))
                             (nreverse groups)))))))

(defun shanks-grammar--deep-merge (e)
  (shanks-case e
    ((:pred vectorp) (vconcat (shanks-grammar--merge-suffixes (append e nil))))
    (((* + | and)@op . es) (cons op (shanks-grammar--merge-suffixes es)))
    (((@ @+)@op v el) (list op v (shanks-grammar--deep-merge el)))
    ;; A group with a bare `|' in it is a choice, never a rule's call.
    ((:list head . _) :if (and (memq '| e) (not (memq head '(do if))))
     (car (shanks-grammar--merge-suffixes e)))
    (_ e)))

(defun shanks-grammar--normalise (e)
  "E with E@var written as (@ var E)."
  (cond
   ((and (symbolp e) (shanks-grammar--parse-binding e))
    (shanks-let (((el var append) (shanks-grammar--parse-binding e)))
      (list (if append '@+ '@) var el)))
   (t e)))

(defun shanks-grammar--describe (e)
  "How E is named in an error message: \"expected ...\"."
  (shanks-case (shanks-grammar--normalise e)
    ((:pred stringp) (format "`%s'" e))
    ((:pred symbolp) :if (shanks-grammar--rule-p e)
     (or (nth 2 (shanks-grammar--split-rule (cdr (shanks-grammar--rule-p e))))
         (replace-regexp-in-string "_" " " (symbol-name e))))
    ((:pred symbolp) (or (cdr (assq e (shanks-grammar--opt :class-names)))
                        (downcase (symbol-name e))))
    (((@ @+) _ el) (shanks-grammar--describe el))
    ((| . alts) (mapconcat #'shanks-grammar--describe alts " or "))
    ((and first . _) (shanks-grammar--describe first))
    ((_@r . _) :if (symbolp r)
     (if (shanks-grammar--rule-p r) (shanks-grammar--describe r) (format "%s" e)))
    ((:pred vectorp) (shanks-grammar--describe (aref e 0)))
    (_ (format "%s" e))))

(defun shanks-grammar--vars (elements)
  "The variables bound in ELEMENTS."
  (let ((vars nil))
    (cl-labels ((walk (e)
                  (setq e (shanks-grammar--normalise e))
                  (shanks-case e
                    (((@ @+) var el) (cl-pushnew var vars) (walk el))
                    (((* + | and) . es) (mapc #'walk es))
                    ;; Variables set in (do (setq VAR ...)) belong to the rule too.
                    ((do . forms)
                     (dolist (f forms)
                       (when (eq (car-safe f) 'setq)
                         (cl-loop for (v) on (cdr f) by #'cddr do (cl-pushnew v vars)))))
                    ((:pred vectorp) (mapc #'walk e)))))
      (mapc #'walk elements))
    (nreverse vars)))

(defun shanks-grammar--store (var append value)
  (cond ((null var) value)
        (append `(setq ,var (append ,var (list ,value))))
        (t `(setq ,var ,value))))

(defun shanks-grammar--element (e var append)
  "Code that tries element E: it returns non-nil if E applies (and keeps
its value in VAR), nil if E's first token isn't there."
  (setq e (shanks-grammar--normalise e))
  (shanks-case e
    ((:pred stringp)
     (let ((tok (intern e)))
       `(when (eq (,(shanks-grammar--opt :peek)) ',tok)
          ,(if var
               (shanks-grammar--store var append `(,(shanks-grammar--opt :value) (,(shanks-grammar--opt :next))))
             `(,(shanks-grammar--opt :next)))
          t)))
    ((:pred symbolp) :if (shanks-grammar--rule-p e)
     (shanks-grammar--check-arity e 0)
     (shanks-grammar--element (list e) var append))
    ((:pred symbolp)
     (let ((test (or (cdr (assq e (shanks-grammar--opt :classes)))
                     (error "Unknown rule or token class %s" e))))
       `(when (,test (,(shanks-grammar--opt :peek)))
          ,(if var
               (shanks-grammar--store var append `(,(shanks-grammar--opt :value) (,(shanks-grammar--opt :next))))
             `(,(shanks-grammar--opt :next)))
          t)))
    (((@ @+) v el)
     (shanks-grammar--element el v (eq (car e) '@+)))
    ((:pred vectorp)
     `(progn ,(shanks-grammar--sequence (append e nil)) t))
    ((and . es) (shanks-grammar--sequence es))
    ((* . es)
     `(progn (while ,(shanks-grammar--sequence es)) t))
    ((+ . es)
     `(when ,(shanks-grammar--sequence es)
        (while ,(shanks-grammar--sequence es))
        t))
    ((| . alts)
     `(or ,@(mapcar (lambda (a) (shanks-grammar--element a var append)) alts)))
    ((if expr) `(and ,expr t))
    ((do . exprs) `(progn ,@exprs t))
    ((_@r . args) :if (shanks-grammar--rule-p r)
     (shanks-grammar--check-arity r (length args))
     (let ((v (gensym "v")))
       `(let ((,v (,(shanks-grammar--fn r) ,@args)))
          (unless (eq ,v shanks-grammar-nomatch)
            ,(if var (shanks-grammar--store var append v) v)
            t))))
    (_ (error "Not a grammar element: %S" e))))

(defun shanks-grammar--required (e)
  "Code for element E where it is required: a syntax error if missing."
  `(or ,(shanks-grammar--element e nil nil)
       (,(shanks-grammar--opt :error) "expected %s" ,(shanks-grammar--describe e))))

(defun shanks-grammar--optional-p (e)
  (setq e (shanks-grammar--normalise e))
  (shanks-case e
    ((:pred vectorp) t)
    ((* . _) t)
    ((do . _) t)
    (((@ @+) _ el) (shanks-grammar--optional-p el))
    (_ nil)))

(defun shanks-grammar--sequence (elements)
  "Code that tries ELEMENTS in order: nil if the first doesn't apply,
an error if a later required one is missing, otherwise non-nil.  Leading
optional elements are tried, and the sequence applies from the first
element that is not optional."
  (cond
   ((null elements) t)
   ;; A predicate guards what follows it: the sequence applies only if
   ;; it holds and the next element applies.
   ((eq (car-safe (car elements)) 'if)
    `(and ,(cadr (car elements)) ,(shanks-grammar--sequence (cdr elements))))
   ((shanks-grammar--optional-p (car elements))
    `(progn ,(shanks-grammar--element (car elements) nil nil)
            ,(shanks-grammar--sequence (cdr elements))))
   (t
    `(when ,(shanks-grammar--element (car elements) nil nil)
       ,@(mapcar (lambda (e)
                   (if (shanks-grammar--optional-p e)
                       (shanks-grammar--element e nil nil)
                     (shanks-grammar--required e)))
                 (cdr elements))
       t))))

(defun shanks-grammar--compile-rule (rule)
  (shanks-let (((name args desc elements result arrow) (shanks-grammar--split-rule rule)))
    (let ((vars (cl-set-difference (shanks-grammar--vars elements) args)))
      `(defun ,(shanks-grammar--fn name) ,args
         ,(format "Parse %s.\nThis is rule `%s' of the grammar." (or desc name) name)
         (let (,@vars
               ,@(when (shanks-grammar--opt :span)
                   `((shanks-grammar--start (,(shanks-grammar--opt :position))))))
           (if ,(shanks-grammar--sequence elements)
               ,(let ((value (if arrow result
                               (if (= (length vars) 1) (car vars) t))))
                  (if (shanks-grammar--opt :span)
                      `(,(shanks-grammar--opt :span) ,value shanks-grammar--start)
                    value))
             shanks-grammar-nomatch))))))

(defmacro shanks-defgrammar (name options &rest rules)
  "Define the grammar NAME by RULES, and a parsing function for each rule.
OPTIONS is a plist: :prefix, the prefix of the functions' names; :peek,
:next and :value, functions to look at the next token's type, take the
next token and get a token's value; :error, a function called with a
format string and arguments to signal a syntax error; :classes, an alist
from a token class (such as ID) to a predicate on token types;
:class-names, how to name a class in errors; :span and :position,
functions to note where each rule's value came from: (SPAN VALUE START)
is called with what (POSITION) returned when the rule began, and
returns the value to use."
  (declare (indent 2))
  (let ((shanks-grammar--rules rules)
        (shanks-grammar--opts options))
    `(progn
       (put ',name 'shanks-grammar ',rules)
       ,@(mapcar #'shanks-grammar--compile-rule rules)
       ',name)))

;;; Showing a grammar

(defun shanks-grammar--show (e)
  (setq e (shanks-grammar--normalise e))
  (shanks-case e
    ((:pred stringp) (format "'%s'" e))
    ((:pred symbolp) (symbol-name e))
    (((@ @+) _ el) (shanks-grammar--show el))
    ((:pred vectorp) (format "[%s]" (mapconcat #'shanks-grammar--show e " ")))
    ((* . es) (format "{%s}" (mapconcat #'shanks-grammar--show es " ")))
    ((+ . es) (format "%s {%s}" (mapconcat #'shanks-grammar--show es " ")
                        (mapconcat #'shanks-grammar--show es " ")))
    ((| . alts) (format "(%s)" (mapconcat #'shanks-grammar--show alts " | ")))
    ((and . es) (format "(%s)" (mapconcat #'shanks-grammar--show es " ")))
    ((if . _) nil)
    ((do . _) nil)
    ((:list r . _) (symbol-name r))
    (_ (format "%S" e))))

(defun shanks-grammar-ebnf (grammar)
  "GRAMMAR's rules as EBNF text, without their actions."
  (mapconcat
   (lambda (rule)
     (shanks-let (((name _args _desc elements _ _) (shanks-grammar--split-rule rule)))
       (format "%s\n  : %s\n  ;\n" name
               (string-join (delq nil (mapcar #'shanks-grammar--show elements)) " "))))
   (get grammar 'shanks-grammar) "\n"))

;;; Printing the grammar as ponyc does

;; ponyc prints its grammar in ANTLR v3 notation with `ponyc --antlr'
;; (src/libponyc/ast/bnfprint.c); its repository keeps the result as
;; pony.g.  What follows is the same algorithm, so that a grammar written
;; in parser.c's order and shape prints the same text.  It builds a tree
;; of the rules, as ponyc's parsing macros do; simplifies it, inlining
;; rules that are a single token or reference and rules marked :inline;
;; moves some alternatives inside repetitions into rules named antlr_N,
;; to avoid a bug in ANTLR's interpreter; and prints each rule that is
;; used, last defined first.
;;
;; Nodes: (seq . KIDS), (or OPTIONAL . KIDS), (repeat KID), (rule NAME),
;; (token NAME), (quoted TEXT), nop and never.

(defconst shanks-grammar--class-names '((EOF . ""))
  "Token classes that ponyc prints under another name.")

(defun shanks-grammar--bnf-seq (elements)
  (cons 'seq (delq nil (mapcar #'shanks-grammar--bnf elements))))

(defun shanks-grammar--bnf (e)
  "The ponyc-style tree for grammar element E."
  (setq e (shanks-grammar--normalise e))
  (shanks-case e
    ((:pred stringp) (list 'or nil (list 'quoted e)))
    ((:pred symbolp)
     (if (shanks-grammar--rule-p e)
         (list 'or nil (list 'rule e))
       (list 'or nil (list 'token (or (cdr (assq e shanks-grammar--class-names))
                                      (symbol-name e))))))
    (((@ @+) _ el) (shanks-grammar--bnf el))
    ((:pred vectorp) (list 'or t (shanks-grammar--bnf-seq (append e nil))))
    ((* . es) (list 'repeat (shanks-grammar--bnf-seq es)))
    ((+ . es) (list 'seq (shanks-grammar--bnf-seq es)
                      (list 'repeat (shanks-grammar--bnf-seq es))))
    ((| . alts) (cons 'or (cons nil (mapcar #'shanks-grammar--bnf alts))))
    ((and . es) (shanks-grammar--bnf-seq es))
    (((if do) . _) nil)
    ((:list r . _) (list 'or nil (list 'rule r)))))

(defvar shanks-grammar--defs nil
  "While printing: the alist from rule name to (INLINE . TREE).")

(defvar shanks-grammar--changed nil
  "While printing: whether a pass of simplification changed anything.")

(defun shanks-grammar--simplify-kids (kids)
  "Simplify KIDS, dropping those that never match or do nothing.
Return (KIDS ANY-NEVER ANY-NOP)."
  (let (out never nop)
    (dolist (k kids)
      (let ((k (shanks-grammar--simplify k)))
        (shanks-case k
          ('never (setq never t shanks-grammar--changed t))
          ('nop (setq nop t shanks-grammar--changed t))
          (_ (push k out)))))
    (list (nreverse out) never nop)))

(defun shanks-grammar--simplify (node)
  "One pass of ponyc's bnf_simplify_node over NODE."
  (shanks-case node
    ((seq . kids)
     (shanks-let (((kids never _) (shanks-grammar--simplify-kids kids)))
       (cond (never (setq shanks-grammar--changed t) 'never)
             ((null kids) (setq shanks-grammar--changed t) 'nop)
             ((null (cdr kids)) (setq shanks-grammar--changed t) (car kids))
             (t (cons 'seq kids)))))
    ((or opt . kids)
     (shanks-let (((kids _ nop) (shanks-grammar--simplify-kids kids)))
       (when nop (setq opt t shanks-grammar--changed t))
       (cond ((null kids) (setq shanks-grammar--changed t) (if opt 'nop 'never))
             ((and (null (cdr kids)) (not opt)) (setq shanks-grammar--changed t) (car kids))
             (t (cons 'or (cons opt kids))))))
    ((repeat kid)
     (let ((kids (car (shanks-grammar--simplify-kids (list kid)))))
       (if kids (list 'repeat (car kids)) (setq shanks-grammar--changed t) 'nop)))
    ((rule name)
     (let* ((def (cdr (assq name shanks-grammar--defs)))
            (tree (cdr def)))
       (if (or (memq tree '(never nop))
               (memq (car-safe tree) '(token quoted rule))
               (car def))
           (progn (setq shanks-grammar--changed t) (copy-tree tree))
         node)))
    (_ node)))

(defun shanks-grammar--antlr-hack (node hacks)
  "NODE with each alternative inside a repetition whose second choice is
not a token moved to a rule antlr_N, as ponyc does.  HACKS is a cons
whose car is the list of rules made so far, newest first."
  (shanks-case node
    ((seq . kids) (cons 'seq (mapcar (lambda (k) (shanks-grammar--antlr-hack k hacks)) kids)))
    ((or opt . kids)
     (cons 'or (cons opt (mapcar (lambda (k) (shanks-grammar--antlr-hack k hacks)) kids))))
    ((repeat kid)
     (let ((kid (shanks-grammar--antlr-hack kid hacks)))
       (if (and (eq (car-safe kid) 'or) (nth 3 kid)
                (not (memq (car-safe (nth 3 kid)) '(token quoted))))
           (let ((name (intern (format "antlr_%d" (length (car hacks))))))
             (push (cons name kid) (car hacks))
             (list 'repeat (list 'rule name)))
         (list 'repeat kid))))
    (_ node)))

(defun shanks-grammar--refs (node)
  (shanks-case node
    ((rule name) (list name))
    ((seq . kids) (mapcan #'shanks-grammar--refs kids))
    ((or _ . kids) (mapcan #'shanks-grammar--refs kids))
    ((repeat kid) (shanks-grammar--refs kid))))

(defun shanks-grammar--quote-token (text)
  (concat "'"
          (mapconcat (lambda (c)
                       (shanks-case c
                         (?' "\\'") (?\\ "\\\\") (?\n "\\n") (?\r "\\r") (?\t "\\t")
                         (?\b "\\b") (?\f "\\f") (_ (string c))))
                     text "")
          "'"))

(defun shanks-grammar--print (node top)
  "NODE as ponyc's bnf_print writes it; TOP is its top_format."
  (shanks-case node
    ((seq . kids) (shanks-grammar--print-kids kids " " top nil))
    ((or opt . kids)
     (concat (if (and top (not opt))
                 (shanks-grammar--print-kids kids "\n  | " t t)
               (shanks-grammar--print-kids kids " | " nil nil))
             (if opt "?" "")))
    ((repeat kid) (concat (shanks-grammar--print kid nil) "*"))
    (((rule token) name) (format "%s" name))
    ((quoted text) (shanks-grammar--quote-token text))
    ('never "NEVER")
    ('nop "nop")))

(defun shanks-grammar--print-kids (kids separator top kids-top)
  (let ((text (mapconcat (lambda (k) (shanks-grammar--print k kids-top)) kids separator)))
    (if (and (not top) (cdr kids)) (concat "(" text ")") text)))

(defun shanks-grammar-antlr (grammar)
  "GRAMMAR's parser rules in ANTLR notation, printed as `ponyc --antlr'
prints Pony's: the text of pony.g between its `// Parser' line and its
note about antlr_* rules."
  (let* ((rules (get grammar 'shanks-grammar))
         (shanks-grammar--rules rules)
         (shanks-grammar--defs
          (mapcar (lambda (rule)
                    (shanks-let (((name _ _ elements _ _) (shanks-grammar--split-rule rule)))
                      (cons name (cons (and (shanks-grammar--inline-p rule) t)
                                       (shanks-grammar--bnf-seq elements)))))
                  ;; Like ponyc's DEF, which puts each rule first.
                  (reverse rules)))
         (shanks-grammar--changed t))
    (while shanks-grammar--changed
      (setq shanks-grammar--changed nil)
      (dolist (d shanks-grammar--defs)
        (setcdr (cdr d) (shanks-grammar--simplify (cddr d)))))
    (let ((hacks (list nil)))
      (dolist (d shanks-grammar--defs)
        (setcdr (cdr d) (shanks-grammar--antlr-hack (cddr d) hacks)))
      (let* ((used (cons (caar shanks-grammar--defs)
                         (append
                          (mapcan (lambda (d) (shanks-grammar--refs (cddr d))) shanks-grammar--defs)
                          (mapcan (lambda (h) (shanks-grammar--refs (cdr h))) (car hacks)))))
             (printed (append (cl-remove-if-not (lambda (d) (memq (car d) used)) shanks-grammar--defs)
                              (mapcar (lambda (h) (cons (car h) (cons nil (cdr h))))
                                      (reverse (car hacks))))))
        (mapconcat (lambda (d)
                     (format "%s\n  : %s\n  ;\n\n" (car d) (shanks-grammar--print (cddr d) t)))
                   printed "")))))

(defun shanks-grammar-antlr-section (pony.g)
  "The parser rules of PONY.G, the text of ponyc's pony.g: what
`shanks-grammar-antlr' should print for ponyc's grammar."
  (let ((from (string-match "^// Parser\n\n" pony.g))
        (to (string-match "^// Rules of the form antlr_" pony.g)))
    (and from to (substring pony.g (+ from (length "// Parser\n\n")) to))))

(provide 'shanks-grammar)

;;; shanks-grammar.el ends here
