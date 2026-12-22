;;; shanks-tests.el --- Tests of the debugger and editing support  -*- lexical-binding: t -*-

;; Run with: emacs -Q --batch -L . -l tests/lisp/shanks-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'shanks)
(require 'shanks-remote)
(require 'shanks-edit)

(defconst shanks-tests-dir (file-name-directory (or load-file-name buffer-file-name)))
(defconst shanks-tests-program (expand-file-name "debugee.pony" shanks-tests-dir))

(defun shanks-tests-debug (mode commands &optional breakpoints evaluate)
  "Run the test program under the debugger, answering each stop with the
next of COMMANDS (then `continue').  Return the stops, as strings, and
the program's output."
  (let ((log nil))
    (clrhash shanks-debug--breakpoints)
    (dolist (line breakpoints) (shanks-debug-set-breakpoint shanks-tests-program line))
    (let ((shanks-debug-command-function
           (lambda (reason)
             (let* ((state shanks-debug--stop-state)
                    (frame (car (plist-get state :stack))))
               (push (format "%s %s:%s" reason
                             (shanks--method-description (car frame) (cdr frame))
                             (plist-get state :line))
                     log)
               (when evaluate (push (shanks-debug-eval evaluate) log))
               (or (pop commands) 'continue))))
          (shanks-output-function (lambda (_stream bytes) (push (string-trim bytes) log))))
      (shanks-debug-run (lambda () (shanks-run-path shanks-tests-program nil)) mode))
    (clrhash shanks-debug--breakpoints)
    (nreverse log)))

(ert-deftest shanks-debug-step ()
  (should (equal (shanks-tests-debug 'step '(step step step step step next next))
                 '("step Main.create:20" "step Vec.create:5" "step Vec.create:6"
                   "step Main.create:21" "step Vec.create:5" "step Vec.create:6"
                   "next Vec.add:8" "next Main.create:22"
                   "4" "count 5" "count 12"))))

(ert-deftest shanks-debug-next-into-messages ()
  ;; `next' at the end of a behaviour stops in the next message.
  (should (equal (shanks-tests-debug 'step '(next next next next next next next next))
                 '("step Main.create:20" "next Main.create:21" "next Main.create:22"
                   "next Main.create:23" "next Main.create:24" "next Main.create:25"
                   "4" "next Counter.create:13" "next Counter.inc:15" "next Counter.inc:16"
                   "count 5" "count 12"))))

(ert-deftest shanks-debug-breakpoint-and-eval ()
  (should (equal (shanks-tests-debug 'continue nil '(16) "_n * 2")
                 '("4" "breakpoint Counter.inc:16" "U32: 10" "count 5"
                   "breakpoint Counter.inc:16" "U32: 24" "count 12"))))

(ert-deftest shanks-debug-view ()
  (shanks-tests-debug 'continue nil '(16))
  (with-current-buffer shanks-debug-buffer-name
    (should (string-match-p "by: U32 = 7" (buffer-string)))
    (should (string-match-p "message sent by Main.create +debugee.pony:24" (buffer-string)))))

(ert-deftest shanks-debug-quit ()
  (should (equal (shanks-tests-debug 'step '(quit)) '("step Main.create:20"))))

(defmacro shanks-tests-with-program (&rest body)
  `(with-temp-buffer
     (insert-file-contents shanks-tests-program)
     (shanks-pony-mode)
     (shanks-mode 1)
     ,@body))

(ert-deftest shanks-edit-imenu ()
  (shanks-tests-with-program
   (should (equal (mapcar #'car (shanks-edit-imenu-index)) '("Vec" "Counter" "Main")))))

(ert-deftest shanks-edit-eldoc ()
  (shanks-tests-with-program
   (search-forward "a.add(")
   (let (doc) (shanks-edit-eldoc (lambda (d &rest _) (setq doc d)))
        (should (equal doc "fun Vec.add(o: Vec): Vec")))))

(ert-deftest shanks-edit-completion ()
  (shanks-tests-with-program
   (search-forward "c.inc(7)")
   (insert "\n    a.")
   (should (equal (sort (all-completions "" (nth 2 (shanks-edit-completion-at-point))) #'string<)
                  '("add" "create" "x" "y")))))

(ert-deftest shanks-edit-definitions ()
  (shanks-tests-with-program
   (search-forward "a.ad")
   (let ((id (xref-backend-identifier-at-point 'shanks)))
     (should (equal (mapcar #'xref-item-summary (xref-backend-definitions 'shanks id))
                    '("fun Vec.add(o: Vec): Vec"))))))

(ert-deftest shanks-edit-syntax-error ()
  (shanks-tests-with-program
   (goto-char (point-max))
   (insert "  fun broken( =>\n")
   (let (diags)
     (shanks-edit-flymake (lambda (d &rest _) (setq diags d)))
     (should (= (length diags) 1))
     (should (string-match-p "expected" (flymake-diagnostic-text (car diags)))))))

(ert-deftest shanks-edit-indentation ()
  (let ((files (directory-files (expand-file-name "../" shanks-tests-dir) t "\\.pony\\'")))
    (dolist (f files)
      (with-temp-buffer
        (insert-file-contents f)
        (shanks-pony-mode)
        (let ((before (buffer-string)))
          (indent-region (point-min) (point-max))
          (unless (string-match-p "traits" f)
            (should (equal (buffer-string) before))))))))

(ert-deftest shanks-debug-actors ()
  (let ((seen nil))
    (shanks-tests-debug 'continue nil '(23))
    ;; At the breakpoint, before Counter has run its constructor.
    (let ((shanks-debug-command-function
           (lambda (_reason)
             (setq seen (with-current-buffer shanks-debug-actors-buffer-name (buffer-string)))
             'continue))
          (shanks-output-function #'ignore))
      (clrhash shanks-debug--breakpoints)
      (shanks-debug-set-breakpoint shanks-tests-program 23)
      (shanks-debug-run (lambda () (shanks-run-path shanks-tests-program nil)) 'continue)
      (clrhash shanks-debug--breakpoints))
    (should (string-match-p "^> Main#1  running create" seen))
    (should (string-match-p "^  Counter#1  has work, 0 processed, 1 waiting" seen))
    (should (string-match-p "<- create(OutStream)  from Main.create debugee.pony:22" seen))
    (should (string-match-p "created by Main.create debugee.pony:22" seen))))

(ert-deftest shanks-debug-watch-actor ()
  ;; Watching Counter#1 stops the program when it next gets a message.
  (let ((stops nil))
    (let ((shanks-debug-command-function
           (lambda (reason)
             (push (list reason (plist-get shanks-debug--stop-state :line)) stops)
             (when (= (length stops) 1)
               (shanks-debug-watch-actor
                (cl-find 'Counter shanks-debug--actors
                         :key (lambda (r) (shanks-entity-name
                                           (shanks-obj-entity (shanks-debug-actor-object r)))))))
             'continue))
          (shanks-output-function #'ignore))
      (clrhash shanks-debug--breakpoints)
      (shanks-debug-set-breakpoint shanks-tests-program 24)
      (shanks-debug-run (lambda () (shanks-run-path shanks-tests-program nil)) 'continue)
      (clrhash shanks-debug--breakpoints))
    (should (equal (nreverse stops) '((breakpoint 24) (message 13))))))

(defun shanks-tests-wait (secs &optional until)
  (let ((end (+ (float-time) secs)))
    (while (and (< (float-time) end) (not (and until (funcall until))))
      (accept-process-output nil 0.05))))

(ert-deftest shanks-remote-round-trip ()
  ;; A Pony program using the remote package, run by Shanks in another
  ;; Emacs, driven from the shell.
  (let* ((root (expand-file-name "../../" shanks-tests-dir))
         (output nil)
         (server (make-process :name "remote-server"
                               :command (list (expand-file-name "shanks" root)
                                              (expand-file-name "remote-server.pony" shanks-tests-dir))
                               :filter (lambda (_p s) (setq output (concat output s)))
                               :noquery t)))
    (unwind-protect
        (progn
          (shanks-tests-wait 20 (lambda () (and output (string-match-p "Remote access on" output))))
          (should (string-match-p "Remote access on 127.0.0.1:47878" output))
          (let ((buffer (shanks-remote-connect "127.0.0.1" "47878")))
            (unwind-protect
                (with-current-buffer buffer
                  (shanks-tests-wait 5 (lambda () shanks-remote--actors))
                  (should (equal shanks-remote--actors
                                 '(("counter" ("inc" . "by: I64")
                                    ("scale" . "factor: F32, label: String")
                                    ("get" . "reply")))))
                  (shanks-remote-send-input "let n = 3")
                  (shanks-remote-send-input "counter.inc(n * 7)")
                  (shanks-remote-send-input "counter.scale(1.5, \"scaled\")")
                  (shanks-remote-send-input "counter.get()")
                  (shanks-remote-send-input "counter.inc(\"x\")")
                  ;; The last reply can come after the others, the checker
                  ;; having more to do for it.
                  (shanks-tests-wait 10 (lambda () (and (string-match-p "=> 31" (buffer-string))
                                                        (string-match-p "wrong arguments" (buffer-string)))))
                  (let ((text (buffer-string)))
                    (should (string-match-p "^counter.inc(21): ok$" text))
                    (should (string-match-p "^\\[count\\] 21$" text))
                    (should (string-match-p "^\\[scaled\\] 31$" text))
                    (should (string-match-p "^counter.get() => 31$" text))
                    (should (string-match-p "wrong arguments for counter.inc(by: I64)" text))))
              (kill-buffer buffer))))
      (delete-process server))))

(ert-deftest shanks-remote-exposure ()
  (with-temp-buffer
    (insert "actor T\n  be set(x: F32, s: String) => None\n  be get(reply: RemoteReply) => None\n"
            "  be link(other: T) => None\n")
    (shanks-pony-mode)
    (should (equal (shanks-remote-exposure (cdar (shanks-edit--entities)) "t" "t" "remote")
                   '("remote.expose(\"t\", \"set\", \"x: F32, s: String\","
                     "  {(args: RemoteArgs, reply: RemoteReply) ? => t.set(args.f64(0)?.f32(), args.string(1)?) } val)"
                     "remote.expose(\"t\", \"get\", \"reply\","
                     "  {(args: RemoteArgs, reply: RemoteReply) => t.get(reply) } val)"
                     "// T.link is not exposed: a remote client can only send String, numbers, Bool and RemoteReply.")))))

;; Pony has no operator precedence: infix operators, `as' included, read
;; left to right, and different operators must not be mixed unparenthesised.
(ert-deftest shanks-infix-precedence ()
  (let ((expr (lambda (src)
                (let* ((m (shanks-parse-string (format "primitive P\n  fun f(x: U8, y: U8): U8 => %s\n" src)))
                       (method (car (shanks-entity-method-list (car (shanks-module-entities m))))))
                  (shanks-method-body method)))))
    (should (equal (funcall expr "x + y as U8") '(as (binop + (ref x) (ref y)) (nom U8 nil))))
    (should (equal (funcall expr "x - y - x") '(binop - (binop - (ref x) (ref y)) (ref x))))
    (should (equal (car (funcall expr "(x + y) * x")) 'binop))
    (should (funcall expr "x +? y + x"))
    (should-error (funcall expr "x + y * x") :type 'shanks-syntax-error)
    (should-error (funcall expr "x == y and y == x") :type 'shanks-syntax-error)))

;;; shanks-tests.el ends here
