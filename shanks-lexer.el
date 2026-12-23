;;; shanks-lexer.el --- Lexer for the Pony programming language  -*- lexical-binding: t -*-

;;; Commentary:

;; Turns Pony source text into a vector of tokens, as ponyc's lexer.c
;; does.  Each token is a vector [TYPE VALUE LINE NL] where:
;;
;;   TYPE  is :id, :int, :float or :string for identifiers and
;;         literals, or the interned symbol of a keyword or operator
;;         (for example `if', `=>', `+~', `#read').  Four symbols have
;;         a second form when they start a line, as in ponyc:
;;         LPAREN_NEW, LSQUARE_NEW, MINUS_NEW and MINUS_TILDE_NEW.  So
;;         `foo\n(x)' is two expressions where `foo(x)' is a call.
;;   VALUE is the identifier name (a string), the number, the string
;;         literal's bytes as a unibyte string, or the symbol's text.
;;   LINE  is the 1-based source line.
;;   NL    is non-nil if a newline came before this token: the
;;         grammar's TK_NEWLINE, which separates statements.
;;
;; A block comment hides a newline before it from the newline forms,
;; but not from NL, again as in ponyc.  An annotation such as \nodoc\
;; is three tokens, `\', an identifier and `\', which the grammar takes
;; where ponyc's does.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'shanks-grammar)

(define-error 'shanks-syntax-error "Pony syntax error")

(defconst shanks-keywords
  (cl-remove-if (lambda (k) (string-prefix-p "#" k)) shanks-grammar-lexed-keywords)
  "Reserved words of Pony, from the grammar's keywords (but #read and
the like, which are lexed apart).")

(defconst shanks-keyword-table
  (let ((h (make-hash-table :test 'equal)))
    (dolist (k shanks-keywords h)
      (puthash k (intern k) h))))

(defconst shanks-gencap-regexp
  (concat (regexp-opt (cl-remove-if-not (lambda (k) (string-prefix-p "#" k))
                                        shanks-grammar-lexed-keywords))
          "\\_>")
  "The generic capabilities, #read and the like.")

(defconst shanks-operators shanks-grammar-lexed-symbols
  "Operator and punctuation tokens of Pony: the grammar's symbols, in
its order, a longer symbol before any that begins it.")

(defconst shanks-operator-regexp
  (regexp-opt shanks-operators))

(defconst shanks-newline-forms
  (mapcar (lambda (nt)
            (cons (intern (cadr (assq (car nt) shanks-grammar-symbols)))
                  (intern (substring (symbol-name (cadr nt)) 3))))
          shanks-grammar-newline-tokens)
  "Symbols that are different tokens at the start of a line, from the
grammar's newline-tokens: ( is LPAREN_NEW there.")

(defun shanks--lex-error (fmt &rest args)
  (signal 'shanks-syntax-error
          (list (format "line %d: %s" (line-number-at-pos)
                        (apply #'format fmt args))
                (line-number-at-pos)
                (apply #'format fmt args))))

(defun shanks--utf8-bytes (char)
  "Return the list of UTF-8 bytes encoding CHAR."
  (append (encode-coding-string (string char) 'utf-8) nil))

(defun shanks--read-escape ()
  "Read an escape sequence after a backslash.  Return a list of bytes."
  (let ((c (char-after)))
    (forward-char)
    (shanks-case c
      (?n '(10)) (?t '(9)) (?r '(13)) (?0 '(0)) (?a '(7)) (?b '(8))
      (?f '(12)) (?v '(11)) (?e '(27))
      (?\\ '(92)) (?\" '(34)) (?\' '(39))
      (?x (let ((hex (buffer-substring (point) (+ (point) 2))))
            (forward-char 2)
            (list (string-to-number hex 16))))
      (?u (let ((hex (buffer-substring (point) (+ (point) 4))))
            (forward-char 4)
            (shanks--utf8-bytes (string-to-number hex 16))))
      (?U (let ((hex (buffer-substring (point) (+ (point) 6))))
            (forward-char 6)
            (shanks--utf8-bytes (string-to-number hex 16))))
      (_ (shanks--lex-error "unknown escape \\%c" c)))))

(defun shanks--strip-triple-quoted (s)
  "Apply Pony's rules for triple-quoted string S.
If it begins with a newline, drop that newline and remove the
indentation common to all non-blank lines."
  (if (not (string-prefix-p "\n" s))
      s
    (let* ((lines (split-string (substring s 1) "\n"))
           (indent nil))
      (dolist (l lines)
        (when (string-match "[^ \t]" l)
          (setq indent (if indent (min indent (match-beginning 0))
                         (match-beginning 0)))))
      (setq indent (or indent 0))
      (mapconcat (lambda (l) (if (>= (length l) indent) (substring l indent) ""))
                 lines "\n"))))

(defun shanks--lex-string ()
  "Lex a string literal starting at point.  Return a unibyte string."
  (if (looking-at "\"\"\"")
      (progn
        (forward-char 3)
        (let ((start (point)))
          (unless (search-forward "\"\"\"" nil t)
            (shanks--lex-error "unterminated triple-quoted string"))
          ;; Allow extra quotes at the end: """foo"""" ends with a quote.
          (while (eq (char-after) ?\") (forward-char))
          (encode-coding-string
           (shanks--strip-triple-quoted
            (buffer-substring-no-properties start (- (point) 3)))
           'utf-8)))
    (forward-char)
    (let ((bytes nil))
      (while (not (eq (char-after) ?\"))
        (when (eobp) (shanks--lex-error "unterminated string"))
        (let ((c (char-after)))
          (if (eq c ?\\)
              (progn (forward-char)
                     (dolist (b (shanks--read-escape)) (push b bytes)))
            (forward-char)
            (dolist (b (shanks--utf8-bytes c)) (push b bytes)))))
      (forward-char)
      (apply #'unibyte-string (nreverse bytes)))))

(defun shanks--lex-char ()
  "Lex a character literal starting at point.  Return its integer value."
  (forward-char)
  (let ((value 0))
    (while (not (eq (char-after) ?\'))
      (when (eobp) (shanks--lex-error "unterminated character literal"))
      (let ((c (char-after)))
        (if (eq c ?\\)
            (progn (forward-char)
                   ;; A multi-byte escape gives a multi-byte value.
                   (dolist (b (shanks--read-escape))
                     (setq value (+ (* value 256) b))))
          (forward-char)
          ;; Pony gives a character literal its code point's value.
          (setq value (+ (* value (if (> c 255) #x1000000 256)) c)))))
    (forward-char)
    value))

(defvar shanks--lex-newline nil
  "Non-nil when a newline came before the next token, as ponyc's
lexer->token_newline.")

(defvar shanks--lex-symbol-newline nil
  "Non-nil when the next symbol starts a line, for its newline form:
ponyc's lexer->newline, which a block comment clears.")

(defun shanks--skip-whitespace-and-comments ()
  "Skip whitespace and comments, noting newlines in
`shanks--lex-newline' and `shanks--lex-symbol-newline'."
  (let ((more t))
    (while more
      (setq more nil)
      (let ((start (point)))
        (skip-chars-forward " \t\r\n\f")
        (when (> (point) start)
          (when (save-excursion (search-backward "\n" start t))
            (setq shanks--lex-newline t shanks--lex-symbol-newline t))
          (setq more t)))
      (cond
       ((looking-at "//")
        (end-of-line) (setq more t))
       ((looking-at "/\\*")
        ;; Pony block comments nest.  A newline inside one doesn't count.
        (let ((depth 0))
          (while (progn
                   (cond ((looking-at "/\\*") (cl-incf depth) (forward-char 2))
                         ((looking-at "\\*/") (cl-decf depth) (forward-char 2))
                         ((eobp) (shanks--lex-error "unterminated comment"))
                         (t (forward-char)))
                   (> depth 0))))
        (setq shanks--lex-symbol-newline nil more t))))))

(defun shanks--parse-number (text)
  (let ((clean (replace-regexp-in-string "_" "" text)))
    (cond ((string-match "\\`0[xX]\\(.*\\)" clean)
           (string-to-number (match-string 1 clean) 16))
          ((string-match "\\`0[bB]\\(.*\\)" clean)
           (string-to-number (match-string 1 clean) 2))
          (t (string-to-number clean)))))

(defun shanks--count-newlines (from to)
  (let ((n 0))
    (save-excursion
      (goto-char from)
      (while (search-forward "\n" to t) (cl-incf n)))
    n))

(defun shanks--lex-int (text)
  "The integer TEXT, which as ponyc's lexer must fit in 128 bits."
  (let ((n (shanks--parse-number text)))
    (when (> n 340282366920938463463374607431768211455)
      (shanks--lex-error "overflow in numeric literal"))
    n))

(defun shanks--lex-token ()
  "Lex one token at point.  Return (TYPE . VALUE)."
  (cond
   ((looking-at "0[xX][0-9a-fA-F_]+\\|0[bB][01_]+")
    (goto-char (match-end 0))
    (cons :int (shanks--lex-int (match-string 0))))
   ((looking-at "[0-9][0-9_]*\\(\\.[0-9][0-9_]*\\)?\\([eE][-+]?[0-9]+\\)?")
    (let ((text (match-string 0))
          (floatp (or (match-beginning 1) (match-beginning 2))))
      (goto-char (match-end 0))
      (if floatp
          (cons :float (float (shanks--parse-number text)))
        (cons :int (shanks--lex-int text)))))
   ((looking-at "[A-Za-z_][A-Za-z0-9_]*'*")
    (let* ((text (match-string-no-properties 0))
           (kw (gethash text shanks-keyword-table)))
      (goto-char (match-end 0))
      (cons (or kw :id) text)))
   ((looking-at shanks-gencap-regexp)
    (goto-char (match-end 0))
    (cons (intern (match-string-no-properties 0)) (match-string-no-properties 0)))
   ((eq (char-after) ?\")
    (cons :string (shanks--lex-string)))
   ((eq (char-after) ?\')
    (cons :int (shanks--lex-char)))
   ((looking-at shanks-operator-regexp)
    (let* ((text (match-string-no-properties 0))
           (type (intern text)))
      (goto-char (match-end 0))
      (cons (or (and shanks--lex-symbol-newline (cdr (assq type shanks-newline-forms)))
                type)
            text)))
   (t (shanks--lex-error "unexpected character %c" (char-after)))))

(defun shanks-lex-buffer ()
  "Lex the current buffer and return a vector of tokens.
Each is [TYPE VALUE LINE NEWLINE START END]: NEWLINE is whether a
newline came before it, and START and END are its buffer positions."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil)
          (tokens nil)
          (line 1)
          (last-pos (point-min))
          (shanks--lex-newline t)
          (shanks--lex-symbol-newline t))
      (while (progn
               (shanks--skip-whitespace-and-comments)
               (unless (eobp)
                 (setq line (+ line (shanks--count-newlines last-pos (point))))
                 (setq last-pos (point))
                 (let* ((nl shanks--lex-newline)
                        (start (point))
                        (tok (shanks--lex-token)))
                   (push (vector (car tok) (cdr tok) line nl start (point)) tokens))
                 (setq shanks--lex-newline nil shanks--lex-symbol-newline nil)
                 t)))
      (push (vector :eof nil line t (point) (point)) tokens)
      (vconcat (nreverse tokens)))))

(defun shanks-lex-string (source)
  "Lex the Pony SOURCE string and return a vector of tokens."
  (with-temp-buffer
    (insert source)
    (shanks-lex-buffer)))

(defun shanks-lex-file (path)
  "Lex the Pony source file at PATH."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents path))
    (shanks-lex-buffer)))

(provide 'shanks-lexer)

;;; shanks-lexer.el ends here
