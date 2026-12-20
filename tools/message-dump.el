;;; message-dump.el --- Each ponyc test case: the messages it expects and those Shanks gives  -*- lexical-binding: t -*-
;; ORACLE=/tmp/ponyc-tests.el OUT=/tmp/oracle-dump.json emacs -Q --batch -L . -l tools/message-dump.el
;; Then: tools/message-table.py PONYC-CHECKOUT /tmp/oracle-dump.json > table.csv
(setq load-prefer-newer t)
(require (quote shanks)) (require (quote shanks-check)) (require (quote json))
(load (or (getenv "ORACLE") "/tmp/ponyc-tests.el"))
(let ((builtin (let ((shanks--package "builtin")) (shanks-parse-string shanks-oracle-builtin "builtin.pony")))
      (real-builtin (shanks-check-real-builtin))
      (out nil))
  (dolist (c shanks-oracle-cases)
    (shanks-let (((file name kind pass src expected real) c))
      (when (or (not real) real-builtin)
        (let ((errs (condition-case err
                        (let ((module (let ((shanks--package "$main")) (shanks-parse-string src "main.pony"))))
                          (shanks-check--errors-by-pass
                           (shanks-check-modules (list module) (if real real-builtin (list builtin))) pass))
                      (shanks-syntax-error (list (list nil nil (format "%s" (or (nth 3 err) (nth 1 err))))))
                      (error (list (list nil nil "CRASH"))))))
          (push (list file name kind pass expected (mapcar (lambda (e) (format "%s" (nth 2 e))) errs)) out)))))
  (with-temp-file (or (getenv "OUT") "/tmp/oracle-dump.json")
    (insert (json-encode (mapcar (lambda (r) `((file . ,(nth 0 r)) (name . ,(nth 1 r)) (kind . ,(symbol-name (nth 2 r)))
                                                (pass . ,(nth 3 r)) (expected . ,(vconcat (nth 4 r))) (got . ,(vconcat (nth 5 r)))))
                                 (nreverse out))))))
