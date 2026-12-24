;;; rules-table.el --- Shanks's answers to every goal of the capability judgments  -*- lexical-binding: t -*-

;; Usage: emacs -Q --batch -L . -l tools/rules-table.el
;;
;; Writes pony-0.78.2.goals: for every combination of capabilities
;; and ephemeralities given to the judgments that need no operations
;; from their host (≤ₜ, ⊑, ▷, ⇝ and ⊓), Shanks's answer.  Another reader
;; of pony-0.78.2.rules (hoof's, or tools/rules-interp.py) can check
;; itself against them.  A test checks that the file is current.

(require 'shanks-check)

(defconst shanks-rules-table-file
  (expand-file-name "../spec/pony-0.78.2/pony-0.78.2.goals"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun shanks-rules-table-text ()
  "The goals file's text."
  (let* ((caps '(iso trn ref val box tag \#read \#send \#share \#alias \#any))
         (ephs '(nil ^ !))
         (print-quoted nil) (print-escape-nonascii nil) (print-escape-multibyte nil))
    (with-temp-buffer
      (insert ";; pony-0.78.2.goals --- answers to the capability judgments of pony-0.78.2.rules  -*- mode: lisp-data; coding: utf-8 -*-
;;
;; Written by tools/rules-table.el from Shanks's compiled rules; do not
;; edit.  Each line is (JUDGMENT (INPUT...) ANSWER): ANSWER is t or nil
;; for a predicate, and for a judgment with outputs the list of them, or
;; nil if no rule applies.  The judgments are those of pony-0.78.2.rules
;; whose rules call no operations, so any reader of that file can run
;; them and compare.  The syntax is that file's.\n\n")
      (cl-flet ((out (j args)
                  (let* ((fn (plist-get (alist-get j shanks-rules-judgments) :function)))
                    (insert (prin1-to-string (shanks-rules-file-symbols (list j args (apply fn args)))) "\n"))))
        (dolist (a caps)
          (dolist (b caps) (out '≤ₜ (list a b)))
          (dolist (d '(write extract))
            (dolist (b caps) (out '⇝ (list a b d))))
          (dolist (ae ephs)
            (dolist (b caps)
              (dolist (be ephs)
                (out '⊑ (list a ae b be))
                (out '▷ (list a ae b be))
                (out '⊓ (list a ae b be)))))))
      (buffer-string))))

(when (and noninteractive (not (bound-and-true-p shanks-rules-table-no-write)))
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file shanks-rules-table-file (insert (shanks-rules-table-text))))
  (message "Wrote %s" shanks-rules-table-file))

;;; rules-table.el ends here
