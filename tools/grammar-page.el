;;; grammar-page.el --- Write doc/grammar.html from the grammar file  -*- lexical-binding: t -*-
;; emacs -Q --batch -L . -l tools/grammar-page.el
;;
;; Typesets pony-0.78.2.grammar: its tokens as tables, and each
;; production as a line of EBNF made from its items (rather than
;; ponyc's comment, which is shown beside it), linked to the
;; productions it uses and those that use it.

(require 'cl-lib)
(require 'subr-x)

(defvar grammar-page-file "spec/pony-0.78.2/pony-0.78.2.grammar")
(defvar grammar-page-out "doc/grammar.html")

(defun grammar-page--forms (file)
  "The forms of the grammar FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((forms nil))
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun grammar-page--h (s)
  "S escaped for HTML."
  (let ((s (format "%s" s)))
    (setq s (replace-regexp-in-string "&" "&amp;" s t t))
    (setq s (replace-regexp-in-string "<" "&lt;" s t t))
    (setq s (replace-regexp-in-string ">" "&gt;" s t t))
    (replace-regexp-in-string "\"" "&quot;" s t t)))

(defvar grammar-page--texts nil "Token → its text, from the tables.")
(defvar grammar-page--names nil "Production names.")

(defconst grammar-page--lexical
  '((TK_ID . "ID") (TK_INT . "INT") (TK_FLOAT . "FLOAT") (TK_STRING . "STRING"))
  "Tokens lexed by rules rather than tables, and what to call them.")

(defun grammar-page--token (tk)
  "The token TK, as HTML."
  (let ((text (cdr (assq tk grammar-page--texts)))
        (lex (cdr (assq tk grammar-page--lexical))))
    (cond
     ((eq tk 'TK_NEWLINE)
      "<span class=\"nl\" title=\"TK_NEWLINE: a newline before the next token\">⏎</span>")
     (lex (format "<span class=\"lex\" title=\"%s\">%s</span>" tk lex))
     (text (format "<span class=\"t\" title=\"%s\">%s</span>" tk (grammar-page--h text)))
     (t (format "<span class=\"tk\">%s</span>" tk)))))

(defun grammar-page--production (name)
  "A link to the production NAME."
  (format "<a class=\"p\" href=\"#%s\">%s</a>" name name))

(defun grammar-page--alts (parts)
  "PARTS (HTML), as alternatives."
  (if (cdr parts)
      (concat "<span class=\"g\">(</span>"
              (mapconcat #'identity parts " <span class=\"g\">|</span> ")
              "<span class=\"g\">)</span>")
    (car parts)))

(defun grammar-page--group (open body close)
  "BODY between the grouping marks OPEN and CLOSE."
  (format "<span class=\"g\">%s</span>%s<span class=\"g\">%s</span>" open body close))

(defun grammar-page--items (items)
  "The syntax of ITEMS, as HTML, leaving out those that only shape the tree."
  (string-join (delq nil (mapcar #'grammar-page--item items)) " "))

(defun grammar-page--item (item)
  "The syntax of ITEM, as HTML, or nil if it only shapes the tree."
  (pcase item
    (`(,(or 'token 'skip 'terminate) ,_ . ,tks)
     (let ((html (grammar-page--alts (mapcar #'grammar-page--token tks))))
       (if (eq (car item) 'token) html (format "<span class=\"drop\">%s</span>" html))))
    (`(rule ,_ . ,names) (grammar-page--alts (mapcar #'grammar-page--production names)))
    ;; SEQ takes none or more.
    (`(seq ,_ . ,names)
     (grammar-page--group "{" (grammar-page--alts (mapcar #'grammar-page--production names)) "}"))
    (`(seq-stop-after ,_ ,names ,_)
     (grammar-page--group "{" (grammar-page--alts (mapcar #'grammar-page--production names)) "}"))
    (`(if ,tk . ,items)
     (grammar-page--group "[" (string-join (delq nil (list (grammar-page--token tk)
                                                         (grammar-page--items-or-nil items)))
                                           " ")
                          "]"))
    (`(if-else ,tk ,then ,else)
     (let ((a (string-join (delq nil (list (grammar-page--token tk)
                                           (grammar-page--items-or-nil then)))
                           " "))
           (b (grammar-page--items-or-nil else)))
       (if b
           (grammar-page--group "(" (concat a " <span class=\"g\">|</span> " b) ")")
         (grammar-page--group "[" a "]"))))
    (`(while ,tk . ,items)
     (grammar-page--group "{" (string-join (delq nil (list (grammar-page--token tk)
                                                         (grammar-page--items-or-nil items)))
                                           " ")
                          "}"))
    (`(,(or 'opt 'opt-none) ,item)
     (let ((html (grammar-page--item item)))
       (and html (grammar-page--group "[" html "]"))))
    (`(opt-default ,_ ,item)
     (let ((html (grammar-page--item item)))
       (and html (grammar-page--group "[" html "]"))))
    (`(top ,item) (grammar-page--item item))
    (_ nil)))

(defun grammar-page--items-or-nil (items)
  (let ((html (grammar-page--items items)))
    (and (not (string-empty-p html)) html)))

(defun grammar-page--shaping (items)
  "The items among ITEMS, at any depth, that shape the tree, as HTML."
  (let ((found nil))
    (cl-labels ((walk (item)
                  (pcase item
                    (`(node ,_) (push item found))
                    (`(,(or 'map-id 'reorder 'build 'wrap 'unwrap 'annotate 'scope
                            'set-flag 'set-child-flag 'next-flags 'restart)
                       . ,_)
                     (push item found))
                    (`(,(or 'if 'while) ,_ . ,items) (mapc #'walk items))
                    (`(if-else ,_ ,a ,b) (mapc #'walk a) (mapc #'walk b))
                    (`(,(or 'opt 'opt-none 'top) ,item) (walk item))
                    (`(opt-default ,_ ,item) (walk item)))))
      (mapc #'walk items))
    (mapconcat (lambda (item)
                 (format "<code>%s</code>" (grammar-page--h (prin1-to-string item))))
               (nreverse found) " ")))

(defun grammar-page--uses (items)
  "The productions ITEMS name, at any depth."
  (let ((found nil))
    (cl-labels ((walk (x)
                  (cond ((and (symbolp x) (memq x grammar-page--names)) (cl-pushnew x found))
                        ((consp x) (walk (car x)) (walk (cdr x))))))
      (dolist (item items)
        (pcase item
          (`(,(or 'rule 'seq) ,_ . ,names) (mapc #'walk names))
          (`(seq-stop-after ,_ ,names ,_) (mapc #'walk names))
          (`(annotate ,name) (walk name))
          (`(,(or 'if 'while) ,_ . ,items) (mapc #'walk (grammar-page--uses items)))
          (`(if-else ,_ ,a ,b) (mapc #'walk (grammar-page--uses (append a b))))
          (`(,(or 'opt 'opt-none 'top) ,item) (mapc #'walk (grammar-page--uses (list item))))
          (`(opt-default ,_ ,item) (mapc #'walk (grammar-page--uses (list item)))))))
    (nreverse found)))

(defun grammar-page--token-table (title id rows doc)
  "A section of the token table ROWS ((TOKEN TEXT)...)."
  (concat
   (format "<section id=\"%s\"><h3>%s</h3>\n<p class=\"doc\">%s</p>\n<div class=\"tokens\">" id title doc)
   (mapconcat (lambda (row)
                (format "<div class=\"tok\"><span class=\"t\">%s</span><span class=\"tkn\">%s</span></div>"
                        (grammar-page--h (if (stringp (cadr row)) (cadr row) (format "%s" (cadr row))))
                        (car row)))
              rows "\n")
   "</div></section>\n"))

(defconst grammar-page--style "
:root{color-scheme:light dark;--ink:light-dark(#1d1d1f,#f5f5f7);--muted:light-dark(#6e6e73,#a1a1a6);--rule:light-dark(#d2d2d7,#424245);--bg:light-dark(#fbfbfd,#161618);--card:light-dark(#ffffff,#1d1d20);--accent:light-dark(#7a3e9d,#c79bff);--tok:light-dark(#0b6e4f,#6fdcb0);--lex:light-dark(#9a5b00,#f0b45c)}
body{margin:0;background:var(--bg);color:var(--ink);font:16px/1.5 \"Iowan Old Style\",\"Palatino Linotype\",Palatino,Georgia,serif}
main{max-width:980px;margin:0 auto;padding:48px 24px 96px}
h1{font-size:2rem;margin:0 0 .5rem;font-weight:600}
h2{font-size:1.6rem;margin:4rem 0 .5rem;font-weight:600}
h3{font-size:1.15rem;margin:2.5rem 0 .25rem;font-weight:600;border-bottom:1px solid var(--rule);padding-bottom:.35rem}
code,.t,.tk,.tkn,.lex,.ebnf,.shape{font-family:ui-monospace,\"SF Mono\",Menlo,Consolas,monospace}
.intro,.doc{max-width:70ch}.doc{color:var(--muted);margin:.5rem 0 1rem}
.toc{margin:2rem 0 0;padding:1rem 1.4rem;border:1px solid var(--rule);border-radius:10px;max-width:70ch}
.toc ol{margin:.4rem 0 0;padding-left:1.4rem}
a{color:var(--accent);text-decoration:none}a:hover{text-decoration:underline}
.index{columns:4 12em;column-gap:2em;font:14px/1.7 ui-monospace,\"SF Mono\",Menlo,Consolas,monospace;margin:1rem 0}
.index a{display:block}
.tokens{display:grid;grid-template-columns:repeat(auto-fill,minmax(13em,1fr));gap:6px 18px;margin:.75rem 0}
.tok{display:flex;justify-content:space-between;gap:1em;border-bottom:1px dotted var(--rule);padding:2px 0}
.tok .t{font-weight:600}.tkn{color:var(--muted);font-size:.78rem;align-self:center}
.prod{background:var(--card);border:1px solid var(--rule);border-radius:10px;padding:14px 18px;margin:14px 0;scroll-margin-top:16px}
.prod:target{outline:2px solid var(--accent)}
.head{display:flex;align-items:baseline;gap:.8em;flex-wrap:wrap}
.head .name{font:600 1.05rem ui-monospace,\"SF Mono\",Menlo,Consolas,monospace;color:var(--accent)}
.head .start{font:600 .7rem ui-sans-serif,system-ui,sans-serif;letter-spacing:.05em;text-transform:uppercase;color:var(--bg);background:var(--accent);border-radius:4px;padding:1px 6px}
.syntax{font-size:1.08rem;margin:.5rem 0 .3rem;line-height:1.9}
.t{color:var(--tok);background:light-dark(#eef7f3,#15302a);border-radius:4px;padding:0 .3em;white-space:pre}
.lex{color:var(--lex);font-weight:600;font-size:.9em}
.tk{color:var(--muted);font-size:.8em}
.nl{color:var(--muted)}
.drop .t{background:none;border:1px dashed light-dark(#b7d8ca,#2c5a4b)}
.p{font-style:italic}
.g{color:var(--muted);margin:0 .12em}
.ebnf{color:var(--muted);font-size:.85rem}
.meta{font:.8rem/1.6 ui-sans-serif,system-ui,sans-serif;color:var(--muted);margin-top:.4rem}
.meta code{font-size:.78rem;background:light-dark(#f2f2f5,#26262a);border-radius:4px;padding:0 .3em;margin-right:.3em}
.meta .p{font-style:normal}
details{margin-top:.4rem}summary{cursor:pointer;font:.78rem ui-sans-serif,system-ui,sans-serif;color:var(--muted)}
pre{font-size:.8rem;background:light-dark(#f5f5f7,#202024);padding:.6rem .8rem;border-radius:6px;overflow-x:auto}
.legend{font:.9rem/1.8 ui-sans-serif,system-ui,sans-serif;color:var(--muted);max-width:70ch}
")

(defun grammar-page-write ()
  "Write the grammar page."
  (let* ((forms (grammar-page--forms grammar-page-file))
         (get (lambda (head) (cdr (assq head forms))))
         (prods (cl-remove-if-not (lambda (f) (eq (car f) 'production)) forms))
         (start (car (funcall get 'start)))
         (pony (car (funcall get 'pony)))
         (source (car (funcall get 'source)))
         (used-by (make-hash-table :test 'eq)))
    (setq grammar-page--names (mapcar #'cadr prods))
    (setq grammar-page--texts
          (append (funcall get 'symbols) (funcall get 'keywords) (funcall get 'test-keywords)))
    (setq grammar-page--texts (mapcar (lambda (r) (cons (car r) (cadr r))) grammar-page--texts))
    ;; Symbols listed again under another name (TK_MINUS_NEW...) print
    ;; as their first token's text; keep the first of each.
    (dolist (p prods)
      (dolist (u (grammar-page--uses (nthcdr 3 p)))
        (push (cadr p) (gethash u used-by))))
    (with-temp-file grammar-page-out
      (insert
       "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">"
       "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">"
       (format "<title>Pony %s grammar</title>" pony)
       "<style>" grammar-page--style "</style></head><body><main>\n"
       (format "<h1>Pony’s grammar</h1>\n<p class=\"intro\">The tokens and productions of ponyc %s, "
               pony)
       "as its lexer and parser define them, typeset from <code>" grammar-page-file "</code> "
       (format "(made from %s). " (grammar-page--h source))
       "Each production is shown as a line of EBNF built from its items, with ponyc’s own "
       "comment for it beneath; the names of tokens and productions are ponyc’s. "
       "<code>grammar-format-1.md</code> describes the file’s format.</p>\n"
       "<p class=\"legend\">Reading the syntax: "
       "<span class=\"t\">text</span> a token; "
       "<span class=\"drop\"><span class=\"t\">text</span></span> a token that builds no node; "
       "<span class=\"lex\">ID</span> a token lexed by rule; "
       "<span class=\"p\">name</span> a production; "
       "<span class=\"g\">[</span> … <span class=\"g\">]</span> optional; "
       "<span class=\"g\">{</span> … <span class=\"g\">}</span> any number, none included; "
       "<span class=\"nl\">⏎</span> a newline before the next token. "
       "Hover over a token for its ponyc name.</p>\n"
       "<nav class=\"toc\"><strong>Contents</strong><ol>"
       "<li><a href=\"#tokens\">Tokens</a></li>"
       "<li><a href=\"#index\">Productions, A–Z</a></li>"
       "<li><a href=\"#productions\">Productions, in ponyc’s order</a></li></ol></nav>\n"
       "<h2 id=\"tokens\">Tokens</h2>\n"
       "<p class=\"doc\">Also lexed, by rules rather than tables: identifiers (ID), integers (INT), "
       "floats (FLOAT) and strings (STRING), comments and whitespace.</p>\n"
       (grammar-page--token-table
        "Punctuation and operators" "symbols" (funcall get 'symbols)
        "Lexed as the first in this list that the text starts with, so longer ones come first; a later one with the same text is only a name for printing.")
       (grammar-page--token-table
        "Keywords" "keywords" (funcall get 'keywords)
        "A word that isn’t one of these is an identifier.")
       (grammar-page--token-table
        "Test keywords" "test-keywords" (funcall get 'test-keywords)
        "Lexed only when ponyc is testing.")
       (grammar-page--token-table
        "First on a line" "newline-tokens" (funcall get 'newline-tokens)
        "These tokens, first on their line, are lexed as the second: a new expression, not a call or an infix minus.")
       "<h2 id=\"index\">Productions, A–Z</h2>\n<div class=\"index\">"
       (mapconcat #'grammar-page--production
                  (sort (copy-sequence grammar-page--names)
                        (lambda (a b) (string< (symbol-name a) (symbol-name b))))
                  "")
       "</div>\n<h2 id=\"productions\">Productions, in ponyc’s order</h2>\n"
       (format "<p class=\"doc\">A file is parsed as %s. A production is found when its first required token or production is; after that the rest must follow. No look-ahead and no left recursion.</p>\n"
               (grammar-page--production start))
       (mapconcat
        (lambda (p)
          (pcase-let ((`(production ,name ,doc . ,items) p))
            (let ((shape (grammar-page--shaping items))
                  (users (reverse (gethash name used-by))))
              (concat
               (format "<section class=\"prod\" id=\"%s\"><div class=\"head\"><span class=\"name\">%s</span>%s</div>\n"
                       name name (if (eq name start) "<span class=\"start\">start</span>" ""))
               "<div class=\"syntax\">" (grammar-page--items items) "</div>\n"
               (if (and (stringp doc) (not (string-empty-p doc)))
                   (format "<div class=\"ebnf\">ponyc: %s</div>\n" (grammar-page--h doc))
                 "")
               "<div class=\"meta\">"
               (if (string-empty-p shape) "" (concat "Tree: " shape "<br>"))
               (if users
                   (concat "Used by: " (mapconcat #'grammar-page--production users ", "))
                 "Used by no other production.")
               "</div>\n"
               "<details><summary>As written in the file</summary><pre>"
               (grammar-page--h (pp-to-string p))
               "</pre></details></section>\n"))))
        prods "")
       "</main></body></html>\n"))))

(grammar-page-write)
