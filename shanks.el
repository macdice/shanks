;;; shanks.el --- An interpreter for the Pony programming language  -*- lexical-binding: t -*-

;; Author: Thomas Munro
;; Keywords: languages
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Shanks runs Pony programs inside Emacs.
;;
;; From the command line:
;;
;;   ./shanks path/to/program.pony [args...]
;;   ./shanks path/to/package-directory [args...]
;;
;; or equivalently
;;
;;   emacs -Q --batch -L . -l shanks -f shanks-batch-run FILE [ARGS...]
;;
;; Inside Emacs:
;;
;;   M-x shanks-run-buffer   run the Pony program in the current buffer
;;                           (C-c C-c in .pony buffers, via `shanks-mode')
;;   M-x shanks-run-file     run a .pony file or a directory of them
;;
;; What works and what doesn't is described in README.md.

;;; Code:

(require 'cl-lib)
(require 'shanks-lexer)
(require 'shanks-parser)
(require 'shanks-runtime)
(require 'shanks-builtin)
(require 'shanks-files)
(require 'shanks-net)
(require 'shanks-compile)

(defgroup shanks nil
  "An interpreter for Pony."
  :group 'languages)

(defcustom shanks-output-buffer "*shanks*"
  "Buffer that receives the output of programs run interactively."
  :type 'string)

(defcustom shanks-package-directories nil
  "Directories to search for packages named in `use' clauses.
The PONYPATH environment variable is searched as well.  Point this
at the `packages' directory of a ponyc checkout to use the parts of
the standard library that Shanks does not provide itself."
  :type '(repeat directory))

(defcustom shanks-max-lisp-depth 100000
  "Value for `max-lisp-eval-depth' while a Pony program runs.
Each Pony call uses several Lisp frames, so deep recursion needs this."
  :type 'integer)

(defconst shanks-native-packages
  '("builtin" "collections" "itertools" "format" "random" "time" "debug"
    "promises" "files")
  "Packages implemented in Lisp by shanks-builtin.el.")

(defun shanks-reset ()
  "Forget any previously loaded program."
  (clrhash shanks-entities)
  (clrhash shanks--package-entities)
  (clrhash shanks--alias-table)
  (clrhash shanks--package-uses)
  (clrhash shanks--generic-primitives)
  (clrhash shanks--string-literals)
  (let ((doomed nil))
    (maphash (lambda (k _v) (unless (symbolp k) (push k doomed))) shanks--primitive-instances)
    (dolist (k doomed) (remhash k shanks--primitive-instances)))
  (setq shanks--queue-head nil
        shanks--queue-tail nil
        shanks-exit-code 0
        shanks-messages-processed 0
        shanks--timers nil
        shanks--input-notify nil
        shanks--virtual-now 0)
  (shanks-net-reset))

(defun shanks--native-package-p (native dir)
  "Does the native type NATIVE implement a type of the package in DIR?"
  (let ((pkg (or (plist-get native :package) "builtin")))
    (string-suffix-p (concat "/" pkg "/") (file-name-as-directory dir))))

(defun shanks-register-module (module &optional main)
  (dolist (e (shanks-module-entities module))
    (unless (or (and (not main) (eq (shanks-entity-name e) 'Main))
                ;; Types implemented in Lisp win over the stdlib's source,
                ;; which may use C functions and raw pointers.
                (and (not main)
                     (let ((native (gethash (shanks-entity-name e) shanks-native-types)))
                       (and native (not (plist-get native :fallback))
                            ;; Only replace the same package's type.
                            (shanks--native-package-p native (shanks-entity-package e))))))
      (when (and main (gethash (cons (shanks-entity-package e) (shanks-entity-name e))
                               shanks--package-entities))
        (signal 'shanks-syntax-error
                (list (format "%s: type %s is defined more than once"
                              (shanks-module-file module) (shanks-entity-name e)))))
      (shanks-register-entity e))))

(defun shanks-source-files (path)
  "The .pony files making up the program at PATH (a file or directory)."
  (if (file-directory-p path)
      (or (directory-files path t "\\`[^.].*\\.pony\\'")
          (error "No .pony files in %s" path))
    (list path)))

(defun shanks--package-files (dir)
  "The source files of the package in DIR, leaving out its tests.
By convention the stdlib keeps tests in _test.pony and _test_*.pony,
except in pony_test itself, where such names are ordinary code."
  (let ((files (directory-files dir t "\\`[^.].*\\.pony\\'")))
    (if (equal (file-name-nondirectory (directory-file-name dir)) "pony_test")
        files
      (cl-remove-if (lambda (f) (string-match-p "\\`_test\\(_.*\\)?\\.pony\\'"
                                                (file-name-nondirectory f)))
                    files))))

(defconst shanks--own-packages
  (expand-file-name "packages" (file-name-directory (or load-file-name buffer-file-name)))
  "Packages written in Pony that come with Shanks: `net', which stands in
for ponyc's (whose sockets are C code), and `remote'.")

(defun shanks--search-path ()
  (append (list shanks--own-packages)
          (split-string (or (getenv "PONYPATH") "") path-separator t)
          shanks-package-directories))

(defun shanks--find-package (name from-dir)
  "The directory of package NAME, used from a file in FROM-DIR."
  (cl-loop for dir in (cons from-dir (shanks--search-path))
           for candidate = (expand-file-name name dir)
           when (and (file-directory-p candidate)
                     (directory-files candidate nil "\\.pony\\'"))
           return (file-name-as-directory candidate)))

(defun shanks-parse-package-files (files package)
  (let ((shanks--package package))
    (mapcar #'shanks-parse-file files)))

(defvar shanks--pending-aliases nil
  "Aliases found by `shanks-load-program', as (PACKAGE ALIAS TARGET).")

(defun shanks-load-program (path &optional main-modules)
  "Parse the program at PATH and every package it uses.
If MAIN-MODULES is given, it is the already parsed main package.
Return a list of (MODULES . MAIN-P) groups."
  (let* ((path (expand-file-name path))
         (main-dir (file-name-as-directory
                    (if (file-directory-p path) path (file-name-directory path))))
         (main-modules (or main-modules
                           (shanks-parse-package-files (shanks-source-files path) "$main")))
         (groups (list (cons main-modules t)))
         (seen (make-hash-table :test 'equal))
         (aliases nil)
         (todo (mapcar (lambda (m) (cons m main-dir)) main-modules)))
    (while todo
      (pcase-let ((`(,module . ,dir) (pop todo)))
        (dolist (use (shanks-module-uses module))
          (let ((name (car use)))
            (let ((from (shanks-module-file module))
                  (target (shanks--find-package name dir)))
              (if (cadr use)
                  (push (list from (cadr use) (or target name)) aliases)
                (when target (push (list from nil target) aliases))))
            (unless (or (equal name "builtin")
                        (string-prefix-p "lib:" name)
                        (gethash name seen))
              (puthash name t seen)
              (let ((pkg-dir (shanks--find-package name dir)))
                (if (null pkg-dir)
                    ;; A missing native package is fine: Lisp provides it.
                    (unless (member name shanks-native-packages)
                      (push (cons nil name) groups))
                  (unless (gethash pkg-dir seen)
                    (puthash pkg-dir t seen)
                    (let ((mods (shanks-parse-package-files (shanks--package-files pkg-dir)
                                                            pkg-dir)))
                      (push (cons mods nil) groups)
                      (dolist (m mods) (push (cons m pkg-dir) todo)))))))))))
    (setq shanks--pending-aliases aliases)
    (nreverse groups)))


(defun shanks-run-groups (groups args)
  "Run the program made of GROUPS from `shanks-load-program'."
  (shanks-reset)
  (dolist (g groups)
    (when (cdr g)
      (dolist (m (car g)) (shanks-register-module m t))))
  (dolist (g groups)
    (unless (cdr g)
      (dolist (m (car g)) (shanks-register-module m))))
  (setq shanks--missing-packages
        (delq nil (mapcar (lambda (g) (and (null (car g)) (cdr g))) groups)))
  (dolist (a shanks--pending-aliases)
    (if (nth 1 a)
        (puthash (cons (nth 0 a) (nth 1 a)) (nth 2 a) shanks--alias-table)
      (cl-pushnew (nth 2 a) (gethash (nth 0 a) shanks--package-uses) :test #'equal)))
  (shanks--run-main args))

(defun shanks-run-modules (modules args)
  "Run the program made of the parsed MODULES with command line ARGS.
Return the exit code."
  (shanks-reset)
  (dolist (m modules) (shanks-register-module m t))
  (shanks--run-main args))

(defun shanks--run-main (args)
  (let ((main (gethash 'Main shanks-entities))
        (max-lisp-eval-depth (max max-lisp-eval-depth shanks-max-lisp-depth))
        (shanks--current-method nil))
    (unless (and main (eq (shanks-entity-kind main) 'actor))
      (shanks-fail "the program has no actor called Main"))
    (let ((env (shanks-make-env (shanks--strip-runtime-options args))))
      (catch 'shanks-exit
        ;; As in ponyc, primitives' _init runs before Main is created and
        ;; their _final after the program has finished.
        (shanks--run-primitive-hooks '_init)
        (shanks-construct main 'create (list env) nil nil)
        (shanks-run-scheduler)
        (shanks--run-primitive-hooks '_final)
        shanks-exit-code))))

(defun shanks--strip-runtime-options (args)
  "ARGS without the --pony... options that the Pony runtime consumes."
  (let ((result nil) (rest args))
    (while rest
      (let ((a (pop rest)))
        (cond ((equal a "--") (setq result (append (reverse rest) result) rest nil))
              ((string-match "\\`--pony[a-z]+\\(=.*\\)?\\'" a)
               ;; An option given as two words takes its value with it.
               (when (and (not (match-beginning 1)) rest
                          (not (member a '("--ponynoyield" "--ponynoblock" "--ponynopin"
                                           "--ponynoscale" "--ponypinasio" "--ponypin"
                                           "--ponyversion" "--ponyhelp"))))
                 (pop rest)))
              (t (push a result)))))
    (nreverse result)))

(defun shanks--run-primitive-hooks (name)
  "Call method NAME on every user-defined primitive that has one."
  (let ((prims nil))
    (maphash (lambda (_k e)
               (when (and (eq (shanks-entity-kind e) 'primitive)
                          (null (shanks-entity-tparams e))
                          (gethash name (shanks-entity-methods e)))
                 (push e prims)))
             shanks-entities)
    (dolist (e (nreverse prims))
      (shanks-call-method (shanks-construct e 'create nil nil nil) name nil nil))))

(defun shanks-run-path (path args)
  "Run the Pony program at PATH, a file or a directory."
  (shanks-run-groups (shanks-load-program path)
                     (cons (file-name-base (directory-file-name path)) args)))

(defun shanks-run-string (source &optional args)
  "Run the Pony program in the string SOURCE and return its output.
Useful for tests and for experimenting from Lisp."
  (let* ((output nil)
         (shanks-output-function (lambda (_stream bytes) (push bytes output))))
    (shanks-run-modules (list (let ((shanks--package "$main")) (shanks-parse-string source)))
                        (cons "program" args))
    (decode-coding-string (apply #'concat (nreverse output)) 'utf-8)))

;;; Batch mode

(defun shanks--batch-output (stream bytes)
  (if (eq stream 'err)
      (princ (decode-coding-string bytes 'utf-8) #'external-debugging-output)
    ;; Pony writes bytes, not text: pass them through untouched.
    (send-string-to-terminal bytes)))

(defun shanks-batch-run ()
  "Run the program named by the first remaining command line argument."
  ;; Interpreted programs allocate a great deal; collecting garbage less
  ;; often makes them faster.  (Much larger thresholds are slower again.)
  (setq gc-cons-threshold (string-to-number (or (getenv "SHANKS_GC") "4000000")) gc-cons-percentage 0.1)
  (unless command-line-args-left
    (princ "usage: shanks [--check] FILE-OR-DIRECTORY [ARGS...]\n       shanks --grammar\n" #'external-debugging-output)
    (kill-emacs 2))
  (setq debug-on-error (and (getenv "SHANKS_DEBUG") t))
  (when (equal (car command-line-args-left) "ARG:--check")
    (pop command-line-args-left)
    (shanks--batch-check))
  (when (equal (car command-line-args-left) "ARG:--grammar")
    ;; The grammar Shanks parses with: each production of
    ;; pony-0.78.2.grammar, with ponyc's EBNF comment for it.
    (require 'shanks-grammar)
    (dolist (form shanks-grammar)
      (when (eq (car-safe form) 'production)
        (princ (format "%s\n  : %s\n  ;\n\n" (nth 1 form)
                       (replace-regexp-in-string "\n *" "\n    " (nth 2 form))))))
    (setq command-line-args-left nil)
    (kill-emacs 0))
  (let* ((args (mapcar (lambda (a) (if (string-prefix-p "ARG:" a) (substring a 4) a))
                       command-line-args-left))
         (path (pop args))
         (shanks-output-function #'shanks--batch-output)
         (shanks-input-function #'shanks--batch-read-stdin)
         (code
          (condition-case err
              (shanks-run-path path args)
            (shanks-syntax-error
             (princ (format "syntax error: %s\n" (cadr err)) #'external-debugging-output)
             1)
            (shanks-runtime-error
             (princ (format "error: %s\n" (cadr err)) #'external-debugging-output)
             (dolist (frame (seq-take (cdr shanks--error-stack) 12))
               (princ (format "  called from %s\n" frame) #'external-debugging-output))
             1)
            (excessive-lisp-nesting
             (princ "error: recursion too deep for this interpreter\n" #'external-debugging-output)
             1)
            ((debug error)
             (if (string-match-p "Bytecode stack overflow\\|max-lisp-eval-depth"
                                 (error-message-string err))
                 (princ "error: recursion too deep for this interpreter\n"
                        #'external-debugging-output)
             ;; With SHANKS_DEBUG set, Emacs prints a backtrace first.
             (princ (format "internal error in the interpreter: %S\n" err)
                    #'external-debugging-output))
             3))))
    (setq command-line-args-left nil)
    (kill-emacs code)))

(declare-function shanks-check-format-error "shanks-check")
(defvar shanks-check-builtin-directory)

(defun shanks--batch-check ()
  "Check the program named on the command line, print what is wrong and exit."
  (require 'shanks-check)
  (let* ((path (let ((a (pop command-line-args-left)))
                 (and a (if (string-prefix-p "ARG:" a) (substring a 4) a))))
         (code
          (condition-case err
              (let ((errors (shanks-check-path (or path "."))))
                (unless shanks-check-builtin-directory
                  (princ "note: ponyc's builtin package was not found (set PONYPATH), so types from it are not checked\n"
                         #'external-debugging-output))
                (dolist (e errors)
                  (princ (concat (shanks-check-format-error e) "\n") #'external-debugging-output))
                (if errors 1 0))
            (shanks-syntax-error
             (princ (format "syntax error: %s\n" (cadr err)) #'external-debugging-output)
             1))))
    (setq command-line-args-left nil)
    (kill-emacs code)))

;;; Interactive use

(defun shanks--buffer-output (_stream bytes)
  (with-current-buffer (get-buffer-create shanks-output-buffer)
    (goto-char (point-max))
    (let ((inhibit-read-only t)) (insert (decode-coding-string bytes 'utf-8)))))

(defun shanks--run-interactively (thunk)
  (with-current-buffer (get-buffer-create shanks-output-buffer)
    (let ((inhibit-read-only t)) (erase-buffer)))
  (let ((shanks-output-function #'shanks--buffer-output))
    (condition-case err
        (let ((code (funcall thunk)))
          (message "Pony program finished with exit code %d" code))
      (shanks-syntax-error (message "Pony syntax error: %s" (cadr err)))
      (shanks-runtime-error (message "Pony error: %s" (cadr err)))))
  (display-buffer shanks-output-buffer))

(defcustom shanks-check-before-run nil
  "Whether \\[shanks-run-buffer] first checks the program as ponyc would,
and asks before running a program that ponyc would reject."
  :type 'boolean :group 'shanks)

;;;###autoload
(defun shanks-run-buffer ()
  "Run the Pony program in the current buffer.
If the buffer visits a file, the other .pony files in its directory
are part of the program too, and packages it uses are loaded."
  (interactive)
  (when (or (not shanks-check-before-run) (shanks--check-buffer-first))
    (shanks--run-interactively (shanks--buffer-program-thunk))))

(declare-function shanks-check-buffer-program "shanks-check")

(defun shanks--check-buffer-first ()
  "Check the program in this buffer.  Return non-nil to go on and run it:
it has no errors, or the user says to run it anyway."
  (require 'shanks-check)
  (let* ((shanks--package "$main")
         (file buffer-file-name)
         (module (condition-case nil
                     (shanks-parse-tokens (shanks-lex-buffer) (or file (buffer-name)))
                   (shanks-syntax-error nil)))
         (errors (and module (shanks-check-buffer-program module file))))
    (or (null errors)
        (let ((name (or file (buffer-name))))
          (with-current-buffer (get-buffer-create "*Shanks check*")
            (let ((inhibit-read-only t))
              (erase-buffer)
              (dolist (e errors)
                (insert (format "%s:%s: %s\n" name (car e) (cadr e))))
              (compilation-mode))
            (display-buffer (current-buffer)))
          (y-or-n-p (format "ponyc would reject this program (%d error%s); run anyway? "
                            (length errors) (if (cdr errors) "s" "")))))))

(defun shanks--buffer-program-thunk ()
  "A function that runs the program in the current buffer."
  (let* ((source (buffer-substring-no-properties (point-min) (point-max)))
         (file buffer-file-name)
         (name (or file (buffer-name)))
         (dir (if file (file-name-directory file) default-directory)))
    (lambda ()
      (let* ((shanks--package "$main")
             (this (shanks-parse-tokens (shanks-lex-string source) name))
             (others (and file
                          (mapcar #'shanks-parse-file
                                  (cl-remove-if (lambda (f) (file-equal-p f file))
                                                (shanks-source-files dir)))))
             (defines-main (lambda (m)
                             (cl-some (lambda (e) (eq (shanks-entity-name e) 'Main))
                                      (shanks-module-entities m)))))
        ;; A directory of separate one-file programs is common: if
        ;; this buffer has its own Main, leave out files with another.
        (when (funcall defines-main this)
          (setq others (cl-remove-if defines-main others)))
        (shanks-run-groups (shanks-load-program dir (cons this others))
                           (list (file-name-base name)))))))

;;;###autoload
(defun shanks-run-file (path)
  "Run the Pony program in PATH, a .pony file or a directory of them."
  (interactive "fRun Pony program: ")
  (shanks--run-interactively (lambda () (shanks-run-path path nil))))

(declare-function shanks-edit-explain-error "shanks-edit" (&optional pos))
(declare-function shanks-edit-type-hints-mode "shanks-edit" (&optional arg))

;;;###autoload
(define-minor-mode shanks-mode
  "Run and debug Pony programs with Shanks.
\\<shanks-mode-map>\\[shanks-run-buffer] runs the program in this buffer, \\[shanks-debug-buffer] runs it under
the debugger and \\[shanks-debug-toggle-breakpoint] sets or clears a breakpoint.
\\[shanks-edit-explain-error] explains the type error at point by the checker's rules, and
\\[shanks-edit-type-hints-mode] shows the types it infers for local variables.
It also helps with editing: see `shanks-edit-setup'.
Turn it on in Pony buffers, e.g. from `ponylang-mode-hook'."
  :lighter " Shanks"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c C-c") #'shanks-run-buffer)
            (define-key map (kbd "C-c C-d") #'shanks-debug-buffer)
            (define-key map (kbd "C-c C-b") #'shanks-debug-toggle-breakpoint)
            (define-key map (kbd "C-c C-e") #'shanks-edit-explain-error)
            (define-key map (kbd "C-c C-t") #'shanks-edit-type-hints-mode)
            map)
  (if shanks-mode (shanks-edit-setup) (shanks-edit-teardown)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.pony\\'" . shanks--pony-file-mode))

;;;###autoload
(defun shanks--pony-file-mode ()
  "Open a .pony file: in ponylang-mode if installed, with `shanks-mode'."
  (if (fboundp 'ponylang-mode) (ponylang-mode) (shanks-pony-mode))
  (shanks-mode 1))

(require 'shanks-debug)

;; Editing support loads when first used, so that running programs from
;; the command line does not pay for it.
(autoload 'shanks-edit-setup "shanks-edit")
(autoload 'shanks-edit-explain-error "shanks-edit" nil t)
(autoload 'shanks-edit-type-hints-mode "shanks-edit" nil t)
(autoload 'shanks-check-path "shanks-check")
(autoload 'shanks-check-program "shanks-check")
(autoload 'shanks-edit-teardown "shanks-edit")
(autoload 'shanks-pony-mode "shanks-edit" "A simple major mode for Pony." t)
(autoload 'shanks-remote-connect "shanks-remote"
  "Open a shell for the Pony program listening on HOST and PORT." t)
(autoload 'shanks-remote-insert-exposure "shanks-remote"
  "Insert the Pony that lets remote clients reach the behaviours of an actor." t)

;; Tell Eglot about ponyc's language server, pony-lsp.
(defvar eglot-server-programs)
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(((shanks-pony-mode :language-id "pony") (ponylang-mode :language-id "pony"))
                 "pony-lsp")))

(provide 'shanks)

;;; shanks.el ends here
