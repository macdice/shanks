;;; shanks-debug.el --- A stepping debugger for Pony programs run by Shanks  -*- lexical-binding: t -*-

;; Copyright (C) 2011, 2026 Thomas Munro

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run a Pony program under the debugger with M-x shanks-debug-buffer
;; (C-c C-d in `shanks-mode').  It stops before each statement it
;; reaches, shows where with an arrow in the source, and waits:
;;
;;   SPC or s   step: run to the next statement, entering calls
;;   n          next: run to the next statement in this method or its callers
;;   o          out: run until this method returns
;;   c          continue: run until a breakpoint or an error
;;   e          evaluate a Pony expression where the program stopped
;;   b          set or clear a breakpoint on the current line
;;   a          show the actors
;;   q          stop the program
;;
;; C-c C-b in `shanks-mode' sets or clears a breakpoint at any time.
;; While stopped, the *shanks-debug* buffer shows the local variables,
;; the call stack (with, for a behaviour, the chain of methods that
;; sent the message) and the messages waiting to be processed.  A
;; run-time error stops the program where it happened, so that you can
;; look around before it ends.
;;
;; The *shanks-actors* buffer lists the program's actors: which is
;; running, their fields, the messages waiting for each and who sent
;; them, and who created each actor.  w on an actor there stops the
;; program when that actor next receives a message.
;;
;; The debugger costs nothing when it is not in use: its stopping
;; points are compiled into the code only for programs run under it.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'shanks-runtime)
(require 'shanks-compile)

(declare-function shanks--run-interactively "shanks" (thunk))
(declare-function shanks--buffer-program-thunk "shanks" ())
(declare-function shanks-run-path "shanks" (path args))
(defvar shanks-output-buffer)

(defgroup shanks-debug nil
  "The Shanks debugger for Pony programs."
  :group 'shanks)

(defface shanks-debug-breakpoint
  '((((class color) (background light)) :background "#ffd6d6" :extend t)
    (((class color) (background dark)) :background "#5a1e1e" :extend t)
    (t :inverse-video t))
  "Face for lines with a breakpoint.")

(defface shanks-debug-heading '((t :inherit bold))
  "Face for headings in the *shanks-debug* buffer.")

(defvar shanks-debug-command-function #'shanks-debug--wait-for-command
  "Function called when the program stops, with the reason (a symbol).
It returns what to do next: `step', `next', `out', `continue' or `quit'.
The default lets you look around in a recursive edit; tests replace it.")

(defvar shanks-debug-buffer-name "*shanks-debug*")

;;; State

(defvar shanks-debug--mode 'continue
  "How to run: `step', `next', `out', `continue', or `message' to stop
at the next statement because a watched actor received a message.")
(defvar shanks-debug--depth 0
  "For `next' and `out', the call depth when the command was given.")
(defvar shanks-debug--message 0
  "For `next' and `out', the message being processed when the command
was given: once it is done, the method it ran has returned.")
(defvar shanks-debug--breakpoints (make-hash-table :test 'equal)
  "Map from source file name to the lines with breakpoints in it.")
(defvar shanks-debug--locations (make-hash-table :test 'eq :weakness 'key)
  "Map from an entry of `shanks--call-stack' to (ENV LINE FILE), where
that call last was.")
(defvar shanks-debug--origin nil
  "For the behaviour being run, how its message came to be sent:
\(DESCRIPTION FILE LINE ORIGIN) for the sender, ORIGIN being the
sender's own, or nil for the runtime.")
(defvar shanks-debug--messages (make-hash-table :test 'eq :weakness 'key)
  "Map from a queued message's thunk to (TARGET METHOD ARGS ORIGIN).")
(defvar shanks-debug--stop-state nil
  "Where the program is stopped: a plist with :reason :line :file :env
:stack :message.")
(defvar shanks-debug--command nil)
(defvar shanks-debug--actors nil
  "The actors of the program being debugged, newest first, each a
`shanks-debug-actor'.")
(defvar shanks-debug--actor-table (make-hash-table :test 'eq)
  "Map from an actor to its `shanks-debug-actor'.")
(defvar shanks-debug--running nil
  "The actor whose behaviour is running.")

(cl-defstruct shanks-debug-actor
  object                ; the actor
  number                ; 1 for the first actor of its type, and so on
  origin                ; who created it, as in `shanks-debug--origin'
  (processed 0)         ; messages it has started to process
  (watched nil))        ; stop when it next receives a message
(defvar shanks-debug--stopped-buffers nil)
(defvar shanks-debug--file-names (make-hash-table :test 'equal))

(defun shanks-debug--normalise (file)
  "FILE as a key for breakpoints: absolute file names are expanded."
  (when file
    (or (gethash file shanks-debug--file-names)
        (puthash file (if (file-name-absolute-p file)
                          (file-truename (expand-file-name file))
                        file)
                 shanks-debug--file-names))))

(defun shanks-debug--depth ()
  (length shanks--call-stack))

;;; Stopping

(defun shanks-debug--statement (line env)
  "Called before each statement of a program run under the debugger."
  (let ((frame (car shanks--call-stack)))
    (when frame
      (puthash frame (list env line shanks--current-file) shanks-debug--locations)))
  (when (or (shanks-case shanks-debug--mode
              ((:or 'step 'message) t)
              ('next (or (<= (shanks-debug--depth) shanks-debug--depth)
                         (/= shanks-messages-processed shanks-debug--message)))
              ('out (or (< (shanks-debug--depth) shanks-debug--depth)
                        (/= shanks-messages-processed shanks-debug--message)))
              (_ nil))
            (let ((lines (and (> (hash-table-count shanks-debug--breakpoints) 0)
                              (gethash (shanks-debug--normalise shanks--current-file)
                                       shanks-debug--breakpoints))))
              (and lines (memq line lines))))
    (shanks-debug--stop (if (eq shanks-debug--mode 'continue) 'breakpoint shanks-debug--mode)
                        line env)))

(defun shanks-debug--error-stop (message)
  "Called when a run-time error is about to end the program."
  (let ((where (gethash (car shanks--call-stack) shanks-debug--locations)))
    (shanks-debug--stop 'error (or shanks--line (nth 1 where)) (car where) message)))

(defun shanks-debug--stop (reason line env &optional message)
  "Stop the program at LINE, with ENV the scope there, and ask what next."
  (let ((shanks-debug--stop-state
         (list :reason reason :line line :file shanks--current-file :env env
               :stack shanks--call-stack :message message))
        ;; Code run while stopped, such as an expression to evaluate,
        ;; must not stop again.
        (shanks-debug--active nil))
    (shanks-debug--show-location shanks--current-file line)
    (shanks-debug--refresh)
    (shanks-debug--refresh-actors)
    (let ((command (funcall shanks-debug-command-function reason)))
      (shanks-debug--hide-location)
      (shanks-case command
        ((:or 'next 'out)
         (setq shanks-debug--mode command
               shanks-debug--depth (shanks-debug--depth)
               shanks-debug--message shanks-messages-processed))
        ((:or 'step 'continue) (setq shanks-debug--mode command))
        (_ (throw 'shanks-debug-quit nil))))))

;;; Messages

(defun shanks-debug--sender ()
  "Where the running code is, as (DESCRIPTION FILE LINE ORIGIN)."
  (let* ((frame (car shanks--call-stack))
         (where (and frame (gethash frame shanks-debug--locations))))
    (and frame
         (list (shanks--method-description (car frame) (cdr frame))
               (nth 2 where) (nth 1 where) shanks-debug--origin))))

(defun shanks-debug--note-actor (actor)
  "Record the new ACTOR, for the actor window."
  (let* ((entity (shanks-obj-entity actor))
         (number (1+ (cl-count-if (lambda (a) (eq (shanks-obj-entity (shanks-debug-actor-object a))
                                                  entity))
                                  shanks-debug--actors)))
         (record (make-shanks-debug-actor :object actor :number number
                                          :origin (shanks-debug--sender))))
    (push record shanks-debug--actors)
    (puthash actor record shanks-debug--actor-table)))

(defun shanks-debug--wrap-message (thunk actor method args)
  "Record who sent the message that THUNK will run, for the call stack."
  (let* ((origin (shanks-debug--sender))
         (wrapped (lambda ()
                    (let ((shanks-debug--origin origin)
                          (shanks-debug--running actor)
                          (record (gethash actor shanks-debug--actor-table)))
                      (when record
                        (cl-incf (shanks-debug-actor-processed record))
                        (when (shanks-debug-actor-watched record)
                          ;; Stop at the behaviour's first statement.
                          (setf (shanks-debug-actor-watched record) nil)
                          (setq shanks-debug--mode 'message)))
                      (funcall thunk)))))
    (puthash wrapped (list actor method args origin) shanks-debug--messages)
    wrapped))

;;; Showing where the program is

(defun shanks-debug--source-buffer (file)
  "The buffer showing FILE, a file name or the name of a buffer."
  (cond ((null file) nil)
        ((get-buffer file))
        ((get-file-buffer file))
        ((file-exists-p file) (find-file-noselect file))))

(defun shanks-debug--show-location (file line)
  (let ((buffer (shanks-debug--source-buffer file)))
    (when (and buffer line)
      (let ((window (display-buffer buffer '(display-buffer-reuse-window
                                             display-buffer-use-some-window))))
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (goto-char (point-min))
            (forward-line (1- line))
            (back-to-indentation)
            (setq overlay-arrow-position (copy-marker (line-beginning-position)))
            (when window (set-window-point window (point)))
            (shanks-debug-stopped-mode 1)
            (push buffer shanks-debug--stopped-buffers)))))))

(defun shanks-debug--hide-location ()
  (setq overlay-arrow-position nil)
  (dolist (b shanks-debug--stopped-buffers)
    (when (buffer-live-p b)
      (with-current-buffer b (shanks-debug-stopped-mode -1))))
  (setq shanks-debug--stopped-buffers nil))

;;; Describing values

(defvar shanks-debug-print-depth 2
  "How deeply to show the fields of objects inside other objects.")
(defvar shanks-debug-print-length 10
  "How many elements of an array or fields of an object to show.")

(defun shanks-debug-format (v &optional depth)
  "A description of the Pony value V, as Pony would write it."
  (let ((depth (or depth 0)))
    (cond ((eq v shanks-undefined) "<not yet assigned>")
          ((eq v t) "true")
          ((null v) "false")
          ((and (shanks-nat-p v) (eq (shanks-nat-type v) 'None)) "None")
          ((and (consp v) (numberp (cdr v))) (shanks-debug--number (cdr v)))
          ((numberp v) (shanks-debug--number v))
          ((shanks-str-p v)
           (prin1-to-string (decode-coding-string (shanks-str-data v) 'utf-8)))
          ((shanks-tuple-p v)
           (concat "(" (mapconcat (lambda (e) (shanks-debug-format e (1+ depth)))
                                  (shanks-tuple-elems v) ", ")
                   ")"))
          ((shanks-fn-p v) "{lambda}")
          ((shanks-obj-p v) (shanks-debug--format-object v depth))
          ((and (shanks-nat-p v) (eq (shanks-nat-type v) 'Array)
                (consp (shanks-nat-data v)) (vectorp (car (shanks-nat-data v))))
           (let* ((vec (car (shanks-nat-data v)))
                  (n (cdr (shanks-nat-data v)))
                  (shown (min n shanks-debug-print-length)))
             (if (>= depth shanks-debug-print-depth)
                 (format "Array(%d elements)" n)
               (concat "["
                       (mapconcat (lambda (i) (shanks-debug-format (aref vec i) (1+ depth)))
                                  (number-sequence 0 (1- shown)) "; ")
                       (if (> n shown) (format "; ... %d more" (- n shown)) "")
                       "]"))))
          (t (symbol-name (shanks-type-name v))))))

(defun shanks-debug--number (n)
  (if (floatp n)
      (cond ((/= n n) "NaN")
            ((= n 1.0e+INF) "inf")
            ((= n -1.0e+INF) "-inf")
            (t (format "%s" n)))
    (number-to-string n)))

(defun shanks-debug--format-object (obj depth)
  (let* ((entity (shanks-obj-entity obj))
         (name (symbol-name (shanks-entity-name entity)))
         (fields (shanks-entity-fields entity)))
    (if (eq (shanks-entity-kind entity) 'actor)
        (shanks-debug--actor-name obj)
    (if (or (null fields) (eq (shanks-entity-kind entity) 'primitive)
            (>= depth shanks-debug-print-depth))
        name
      (concat name "("
              (mapconcat
               #'identity
               (cl-loop for f in fields
                        for i from 0
                        while (< i shanks-debug-print-length)
                        collect (format "%s = %s" (nth 1 f)
                                        (shanks-debug-format
                                         (aref (shanks-obj-fields obj) i) (1+ depth))))
               ", ")
              (if (> (length fields) shanks-debug-print-length) ", ..." "")
              ")")))))

(defun shanks-debug--type-description (v)
  (cond ((eq v shanks-undefined) "")
        ((and (shanks-obj-p v) (shanks-obj-targs v))
         (format "%s[%s]" (shanks-entity-name (shanks-obj-entity v))
                 (mapconcat #'shanks-debug--type-string (mapcar #'cdr (shanks-obj-targs v)) ", ")))
        ((and (shanks-nat-p v) (shanks-nat-targs v)
              (cl-every #'consp (shanks-nat-targs v)))
         (format "%s[%s]" (shanks-nat-type v)
                 (mapconcat #'shanks-debug--type-string (shanks-nat-targs v) ", ")))
        (t (shanks-describe v))))

(defun shanks-debug--type-string (ty)
  (shanks-case ty
    ((nom name args)
     (if args (format "%s[%s]" name (mapconcat #'shanks-debug--type-string args ", "))
       (symbol-name name)))
    ((union . ts) (concat "(" (mapconcat #'shanks-debug--type-string ts " | ") ")"))
    ((tuple . ts) (concat "(" (mapconcat #'shanks-debug--type-string ts ", ") ")"))
    (_ (format "%s" ty))))

;;; Local variables

(defun shanks-debug--variables (env)
  "The variables visible in ENV, innermost first, as (NAME . VALUE)."
  (let ((seen nil) (result nil))
    (dolist (frame env)
      (dolist (binding (car frame))
        (let ((name (car binding)))
          (unless (or (memq name seen)
                      (eq name 'this)
                      (string-prefix-p "%" (symbol-name name)))
            (push name seen)
            (push (cons name (cadr binding)) result)))))
    (nreverse result)))

(defun shanks-debug--this (env)
  (let ((cell (shanks-env-cell env 'this)))
    (and cell (car cell))))

;;; The *shanks-debug* buffer

(defun shanks-debug--insert-location (file line)
  (if (and file line)
      (insert-text-button (format "%s:%d" (file-name-nondirectory file) line)
                          'follow-link t
                          'help-echo "Show this line"
                          'action (lambda (_)
                                    (let ((b (shanks-debug--source-buffer file)))
                                      (when b
                                        (pop-to-buffer b)
                                        (goto-char (point-min))
                                        (forward-line (1- line))))))
    (insert "?")))

(defun shanks-debug--refresh ()
  "Show the program's state in the *shanks-debug* buffer."
  (let ((state shanks-debug--stop-state)
        (buffer (get-buffer-create shanks-debug-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'shanks-debug-view-mode) (shanks-debug-view-mode))
      (let ((inhibit-read-only t)
            (env (plist-get state :env)))
        (erase-buffer)
        (insert (propertize
                 (shanks-case (plist-get state :reason)
                   ('error "Stopped by an error")
                   ('breakpoint "Stopped at a breakpoint")
                   ('message (format "Stopped as %s received a message"
                                     (shanks-debug--actor-name shanks-debug--running)))
                   (_ "Stopped"))
                 'face 'shanks-debug-heading)
                " at ")
        (shanks-debug--insert-location (plist-get state :file) (plist-get state :line))
        (let ((frame (car (plist-get state :stack))))
          (when frame
            (insert ", in " (shanks--method-description (car frame) (cdr frame)))))
        (insert "\n")
        (when (plist-get state :message)
          (insert (propertize (plist-get state :message) 'face 'error) "\n"))
        ;; Variables
        (insert "\n" (propertize "Variables" 'face 'shanks-debug-heading) "\n")
        (let ((vars (and env (shanks-debug--variables env))))
          (if (null vars) (insert "  (none)\n")
            (dolist (v vars)
              (let ((type (shanks-debug--type-description (cdr v))))
                (insert (format "  %s%s = %s\n" (car v)
                                (if (string-empty-p type) "" (concat ": " type))
                                (shanks-debug-format (cdr v))))))))
        (let ((this (and env (shanks-debug--this env))))
          (when (and (shanks-obj-p this) (shanks-entity-fields (shanks-obj-entity this)))
            (insert (format "  this: %s\n" (shanks-debug--type-description this)))
            (cl-loop for f in (shanks-entity-fields (shanks-obj-entity this))
                     for i from 0
                     do (insert (format "    %s = %s\n" (nth 1 f)
                                        (shanks-debug-format (aref (shanks-obj-fields this) i)))))))
        ;; Calls
        (insert "\n" (propertize "Calls" 'face 'shanks-debug-heading) "\n")
        (let ((first t))
          (dolist (frame (plist-get state :stack))
            (let ((where (gethash frame shanks-debug--locations)))
              (insert (format "  %-36s " (shanks--method-description (car frame) (cdr frame))))
              (if first
                  (shanks-debug--insert-location (plist-get state :file) (plist-get state :line))
                (shanks-debug--insert-location (nth 2 where) (nth 1 where)))
              (setq first nil)
              (insert "\n"))))
        (let ((origin shanks-debug--origin) (n 0))
          (while (and origin (< n 20))
            (insert (format "  %-36s " (concat "message sent by " (nth 0 origin))))
            (shanks-debug--insert-location (nth 1 origin) (nth 2 origin))
            (insert "\n")
            (setq origin (nth 3 origin) n (1+ n)))
          (when (and (plist-get state :stack) (null shanks-debug--origin))
            (insert "  message sent by the runtime\n")))
        ;; Messages
        (let ((waiting (shanks-debug--waiting-messages)))
          (insert "\n" (propertize (format "Messages waiting (%d)" (length waiting))
                                   'face 'shanks-debug-heading)
                  "\n")
          (cl-loop for m in waiting
                   for i from 0
                   while (< i 30)
                   do (shanks-let (((actor method args origin) m))
                        (insert (format "  %s.%s(%s)"
                                        (shanks-debug--actor-name actor)
                                        (shanks-method-name method)
                                        (mapconcat #'shanks-debug-format args ", ")))
                        (when origin
                          (insert (format "  from %s " (nth 0 origin)))
                          (shanks-debug--insert-location (nth 1 origin) (nth 2 origin)))
                        (insert "\n")))
          (when (> (length waiting) 30)
            (insert (format "  ... and %d more\n" (- (length waiting) 30)))))
        (insert "\n" (substitute-command-keys
                      "\\<shanks-debug-stopped-mode-map>\\[shanks-debug-step] step   \\[shanks-debug-next] next   \\[shanks-debug-out] out   \\[shanks-debug-continue] continue   \\[shanks-debug-eval] evaluate   \\[shanks-debug-toggle-breakpoint] breakpoint   \\[shanks-debug-show-actors] actors   \\[shanks-debug-quit] quit\n"))
        (goto-char (point-min))))
    (display-buffer buffer '((display-buffer-reuse-window display-buffer-in-side-window)
                             (side . right) (window-width . 0.4)))))

(defun shanks-debug--waiting-messages ()
  (let ((result nil))
    (dolist (thunk shanks--queue-head)
      (let ((m (gethash thunk shanks-debug--messages)))
        (when m (push m result))))
    (nreverse result)))

;;; The *shanks-actors* buffer

(defvar shanks-debug-actors-buffer-name "*shanks-actors*")

(defcustom shanks-debug-show-actors 'auto
  "Whether to show the actor window when a debugged program stops.
`auto' shows it once the program has more than one actor; t always; nil
only when asked for with \\<shanks-debug-stopped-mode-map>\\[shanks-debug-show-actors]."
  :type '(choice (const auto) (const t) (const nil))
  :group 'shanks-debug)

(defcustom shanks-debug-actors-limit 200
  "The most actors to list in the actor window."
  :type 'integer
  :group 'shanks-debug)

(defun shanks-debug--actor-name (actor)
  "A name for ACTOR, such as Counter#2."
  (let ((record (gethash actor shanks-debug--actor-table)))
    (if record
        (format "%s#%d" (shanks-entity-name (shanks-obj-entity actor))
                (shanks-debug-actor-number record))
      (shanks-debug--type-description actor))))

(defun shanks-debug--waiting-for (actor)
  (cl-remove-if-not (lambda (m) (eq (car m) actor)) (shanks-debug--waiting-messages)))

(defun shanks-debug--insert-origin (origin)
  (if origin
      (progn (insert (nth 0 origin) " ")
             (shanks-debug--insert-location (nth 1 origin) (nth 2 origin)))
    (insert "the runtime")))

(defun shanks-debug--refresh-actors (&optional finished)
  "Show every actor of the program in the *shanks-actors* buffer.
Show the window if `shanks-debug-show-actors' says to, or if it is
already showing.  FINISHED means the program has ended."
  (let ((buffer (get-buffer-create shanks-debug-actors-buffer-name))
        (waiting (shanks-debug--waiting-messages)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'shanks-debug-actors-mode) (shanks-debug-actors-mode))
      (let ((inhibit-read-only t)
            (line (line-number-at-pos))
            (actors (reverse shanks-debug--actors)))
        (erase-buffer)
        (insert (propertize (format "%d actor%s%s" (length actors)
                                    (if (= (length actors) 1) "" "s")
                                    (if finished ", the program has finished" ""))
                            'face 'shanks-debug-heading)
                "  "
                (format "%d message%s waiting\n\n" (length waiting)
                        (if (= (length waiting) 1) "" "s")))
        ;; The running actor first, then those with messages waiting.
        (setq actors
              (append (cl-remove-if-not (lambda (a) (eq (shanks-debug-actor-object a)
                                                         shanks-debug--running))
                                        actors)
                      (cl-remove-if-not (lambda (a) (and (not (eq (shanks-debug-actor-object a)
                                                                   shanks-debug--running))
                                                         (assq (shanks-debug-actor-object a) waiting)))
                                        actors)
                      (cl-remove-if (lambda (a) (or (eq (shanks-debug-actor-object a)
                                                        shanks-debug--running)
                                                    (assq (shanks-debug-actor-object a) waiting)))
                                    actors)))
        (cl-loop for record in actors
                 for i from 0
                 while (< i shanks-debug-actors-limit)
                 do (shanks-debug--insert-actor record waiting finished))
        (when (> (length actors) shanks-debug-actors-limit)
          (insert (format "... and %d more\n" (- (length actors) shanks-debug-actors-limit))))
        (goto-char (point-min))
        (forward-line (1- line))))
    (when (or (get-buffer-window buffer)
              (eq shanks-debug-show-actors t)
              (and (eq shanks-debug-show-actors 'auto) (cdr shanks-debug--actors)))
      (shanks-debug--display-actors buffer))))

(defun shanks-debug--display-actors (buffer)
  (display-buffer buffer '((display-buffer-reuse-window display-buffer-in-side-window)
                           (side . right) (slot . 1) (window-width . 0.4))))

(defun shanks-debug--insert-actor (record waiting finished)
  (let* ((actor (shanks-debug-actor-object record))
         (entity (shanks-obj-entity actor))
         (mine (cl-remove-if-not (lambda (m) (eq (car m) actor)) waiting))
         (start (point)))
    (insert (cond ((eq actor shanks-debug--running) (propertize "> " 'face 'warning))
                  (t "  ")))
    (insert-text-button (shanks-debug--actor-name actor)
                        'face 'shanks-debug-heading
                        'follow-link t
                        'help-echo "Show this actor's definition"
                        'action (lambda (_)
                                  (let ((b (shanks-debug--source-buffer (shanks-entity-file entity))))
                                    (when (and b (shanks-entity-line entity))
                                      (pop-to-buffer b)
                                      (goto-char (point-min))
                                      (forward-line (1- (shanks-entity-line entity)))))))
    (insert (format "  %s, %d processed, %d waiting%s\n"
                    (cond (finished "done")
                          ((eq actor shanks-debug--running)
                           (let ((frame (car (last (plist-get shanks-debug--stop-state :stack)))))
                             (if frame (format "running %s" (shanks-method-name (cdr frame))) "running")))
                          (mine "has work")
                          (t "idle"))
                    (shanks-debug-actor-processed record)
                    (length mine)
                    (if (shanks-debug-actor-watched record)
                        (propertize "  [stops at its next message]" 'face 'warning)
                      "")))
    (cl-loop for f in (shanks-entity-fields entity)
             for i from 0
             do (insert (format "      %s = %s\n" (nth 1 f)
                                (shanks-debug-format (aref (shanks-obj-fields actor) i)))))
    (dolist (m mine)
      (shanks-let (((_ method args origin) m))
        (insert (format "    <- %s(%s)  from " (shanks-method-name method)
                        (mapconcat #'shanks-debug-format args ", ")))
        (shanks-debug--insert-origin origin)
        (insert "\n")))
    (insert "    created by ")
    (shanks-debug--insert-origin (shanks-debug-actor-origin record))
    (insert "\n")
    (put-text-property start (point) 'shanks-actor record)))

(defun shanks-debug-show-actors ()
  "Show the actors of the program being debugged."
  (interactive)
  (shanks-debug--refresh-actors)
  (shanks-debug--display-actors (get-buffer shanks-debug-actors-buffer-name)))

(defun shanks-debug-watch-actor (record)
  "Stop the program when the actor at point next receives a message.
Called again, stop watching it."
  (interactive (list (or (get-text-property (point) 'shanks-actor)
                         (user-error "No actor here"))))
  (setf (shanks-debug-actor-watched record) (not (shanks-debug-actor-watched record)))
  (message (if (shanks-debug-actor-watched record)
               "The program will stop when %s next receives a message"
             "No longer watching %s")
           (shanks-debug--actor-name (shanks-debug-actor-object record)))
  (shanks-debug--refresh-actors))

(defun shanks-debug-actors-next ()
  "Move to the next actor."
  (interactive)
  (let ((here (get-text-property (point) 'shanks-actor))
        (pos (point)))
    (while (and (< pos (point-max)) (eq (get-text-property pos 'shanks-actor) here))
      (setq pos (next-single-property-change pos 'shanks-actor nil (point-max))))
    (goto-char pos)))

(defun shanks-debug-actors-previous ()
  "Move to the previous actor."
  (interactive)
  (let ((pos (previous-single-property-change (point) 'shanks-actor nil (point-min))))
    (when (and pos (> pos (point-min)) (null (get-text-property (1- pos) 'shanks-actor)))
      (setq pos (point-min)))
    (goto-char (or (and pos (previous-single-property-change pos 'shanks-actor nil (point-min)))
                   (point-min)))
    (unless (get-text-property (point) 'shanks-actor)
      (goto-char (or (next-single-property-change (point) 'shanks-actor) (point))))))

;;; Commands while stopped

(defun shanks-debug--wait-for-command (_reason)
  "Let the user look around in a recursive edit until they resume."
  (setq shanks-debug--command nil)
  (message "%s" (substitute-command-keys
                 "Pony program stopped: \\<shanks-debug-stopped-mode-map>\\[shanks-debug-step] step, \\[shanks-debug-next] next, \\[shanks-debug-out] out, \\[shanks-debug-continue] continue, \\[shanks-debug-eval] evaluate, \\[shanks-debug-quit] quit"))
  (recursive-edit)
  (or shanks-debug--command 'quit))

(defun shanks-debug--resume (command)
  (unless shanks-debug--stop-state
    (user-error "No Pony program is stopped in the debugger"))
  (setq shanks-debug--command command)
  (exit-recursive-edit))

(defun shanks-debug-step ()
  "Run to the next statement, entering any method it calls."
  (interactive) (shanks-debug--resume 'step))
(defun shanks-debug-next ()
  "Run to the next statement of this method, or of its caller if it returns."
  (interactive) (shanks-debug--resume 'next))
(defun shanks-debug-out ()
  "Run until the current method returns."
  (interactive) (shanks-debug--resume 'out))
(defun shanks-debug-continue ()
  "Run until a breakpoint, an error or the end of the program."
  (interactive) (shanks-debug--resume 'continue))
(defun shanks-debug-quit ()
  "Stop the program."
  (interactive) (shanks-debug--resume 'quit))

(defun shanks-debug-evaluate (source)
  "Evaluate the Pony expression SOURCE where the program is stopped.
Return the value, or signal an error if it cannot be evaluated."
  (let* ((state (or shanks-debug--stop-state
                    (user-error "No Pony program is stopped in the debugger")))
         (module (shanks-parse-string
                  (concat "primitive _ShanksDebugEval\n  fun apply() =>\n    "
                          (replace-regexp-in-string "\n" "\n    " source)
                          "\n")
                  "*expression*"))
         (method (car (shanks-entity-method-list (car (shanks-module-entities module)))))
         (body (shanks-method-body method))
         (env (or (plist-get state :env) (shanks-env-new nil)))
         (raised t)
         (value nil))
    (catch 'shanks-error
      (setq value (catch 'shanks-return (shanks-eval body env nil)))
      (setq raised nil))
    (when raised (shanks-fail "the expression raised an error"))
    value))

(defun shanks-debug-eval (source)
  "Evaluate the Pony expression SOURCE where the program is stopped, and show it."
  (interactive (list (read-string "Evaluate Pony expression: " nil 'shanks-debug-eval-history)))
  (let ((text (condition-case err
                  (let ((v (shanks-debug-evaluate source)))
                    (format "%s: %s" (shanks-debug--type-description v) (shanks-debug-format v)))
                (shanks-syntax-error (format "Syntax error: %s" (cadr err)))
                (shanks-runtime-error (format "Error: %s" (cadr err))))))
    (shanks-debug--refresh)
    (message "%s" text)
    text))

(defvar shanks-debug-eval-history nil)

;;; Breakpoints

(defun shanks-debug--buffer-source-name ()
  (shanks-debug--normalise (or buffer-file-name (buffer-name))))

(defun shanks-debug--breakpoint-overlays ()
  (cl-remove-if-not (lambda (o) (overlay-get o 'shanks-breakpoint))
                    (overlays-in (point-min) (point-max))))

(defun shanks-debug-toggle-breakpoint ()
  "Set a breakpoint on the current line, or clear the one there."
  (interactive)
  (save-restriction
    (widen)
    (let* ((start (line-beginning-position))
           (existing (cl-find-if (lambda (o) (overlay-get o 'shanks-breakpoint))
                                 (overlays-in start (1+ (line-end-position))))))
      (if existing
          (progn (delete-overlay existing)
                 (message "Breakpoint cleared"))
        (let ((o (make-overlay start (min (point-max) (1+ (line-end-position))) nil t nil)))
          (overlay-put o 'shanks-breakpoint t)
          (overlay-put o 'face 'shanks-debug-breakpoint)
          (overlay-put o 'evaporate t)
          (overlay-put o 'before-string
                       (propertize "*" 'display '(left-fringe filled-rectangle error)))
          (message "Breakpoint set at line %d" (line-number-at-pos start)))))
    (shanks-debug--collect-breakpoints)))

(defun shanks-debug-clear-breakpoints ()
  "Clear every breakpoint."
  (interactive)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (save-restriction
        (widen)
        (mapc #'delete-overlay (shanks-debug--breakpoint-overlays)))))
  (shanks-debug--collect-breakpoints))

(defun shanks-debug--collect-breakpoints ()
  "Gather the breakpoints set in all buffers."
  (clrhash shanks-debug--breakpoints)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (save-restriction
        (widen)
        (let ((overlays (shanks-debug--breakpoint-overlays)))
          (when overlays
            (puthash (shanks-debug--buffer-source-name)
                     (mapcar (lambda (o) (line-number-at-pos (overlay-start o))) overlays)
                     shanks-debug--breakpoints)))))))

(defun shanks-debug-set-breakpoint (file line)
  "Set a breakpoint at LINE of FILE, for programs and tests."
  (push line (gethash (shanks-debug--normalise file) shanks-debug--breakpoints)))

;;; Running programs under the debugger

(defun shanks-debug-run (thunk &optional mode)
  "Run the Pony program that THUNK runs under the debugger.
MODE is how to start: `step' (the default) stops at the first
statement, `continue' runs to the first breakpoint.  Return the exit
code, or nil if the program was stopped."
  (clrhash shanks--code-cache)
  (clrhash shanks-debug--locations)
  (clrhash shanks-debug--actor-table)
  (setq shanks-debug--actors nil)
  (setq shanks-debug--mode (or mode 'step)
        shanks-debug--depth 0)
  (let ((shanks-debug--compiling t)
        (shanks-debug--active t)
        (shanks-debug--origin nil)
        (shanks-debug--running nil)
        (result nil))
    (unwind-protect
        (catch 'shanks-debug-quit
          (setq result (funcall thunk)))
      (shanks-debug--hide-location)
      ;; Code compiled for the debugger checks for stopping points;
      ;; let programs run normally recompile without them.
      (clrhash shanks--code-cache))
    result))

(defun shanks-debug--interactive (thunk mode)
  (when (> (recursion-depth) 0)
    (user-error "A Pony program is already being debugged"))
  (shanks-debug--collect-breakpoints)
  (display-buffer (get-buffer-create shanks-output-buffer))
  (let ((finished nil))
    (shanks--run-interactively
     (lambda ()
       (prog1 (or (shanks-debug-run thunk mode)
                  (progn (message "Pony program stopped") 0))
         (setq finished t))))
    (when finished
      (shanks-debug--refresh-actors t)
      (let ((b (get-buffer shanks-debug-buffer-name)))
        (when b
          (with-current-buffer b
            (let ((inhibit-read-only t))
              (goto-char (point-min))
              (insert (propertize "The program has finished.\n\n" 'face 'shanks-debug-heading)))))))))

;;;###autoload
(defun shanks-debug-buffer (&optional to-breakpoint)
  "Run the Pony program in the current buffer under the debugger.
It stops at the first statement; with a prefix argument, TO-BREAKPOINT,
it runs to the first breakpoint instead."
  (interactive "P")
  (shanks-debug--interactive (shanks--buffer-program-thunk)
                             (if to-breakpoint 'continue 'step)))

;;;###autoload
(defun shanks-debug-file (path &optional to-breakpoint)
  "Run the Pony program in PATH under the debugger."
  (interactive "fDebug Pony program: \nP")
  (shanks-debug--interactive (lambda () (shanks-run-path path nil))
                             (if to-breakpoint 'continue 'step)))

;;; Modes

(defvar shanks-debug-stopped-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "SPC") #'shanks-debug-step)
    (define-key map "s" #'shanks-debug-step)
    (define-key map "n" #'shanks-debug-next)
    (define-key map "o" #'shanks-debug-out)
    (define-key map "c" #'shanks-debug-continue)
    (define-key map "q" #'shanks-debug-quit)
    (define-key map "e" #'shanks-debug-eval)
    (define-key map "b" #'shanks-debug-toggle-breakpoint)
    (define-key map "a" #'shanks-debug-show-actors)
    map)
  "Keys for driving a stopped Pony program.")

(define-minor-mode shanks-debug-stopped-mode
  "On while a Pony program is stopped at a line of this buffer.
\\{shanks-debug-stopped-mode-map}"
  :lighter " Stopped"
  :keymap shanks-debug-stopped-mode-map)

(defvar shanks-debug-actors-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "w" #'shanks-debug-watch-actor)
    (define-key map (kbd "TAB") #'shanks-debug-actors-next)
    (define-key map (kbd "<backtab>") #'shanks-debug-actors-previous)
    map))

(define-derived-mode shanks-debug-actors-mode special-mode "Shanks-Actors"
  "The actors of a Pony program being debugged.
\\[shanks-debug-watch-actor] on an actor stops the program when it next receives a message.
\\{shanks-debug-actors-mode-map}"
  (set-keymap-parent shanks-debug-actors-mode-map
                     (make-composed-keymap shanks-debug-stopped-mode-map special-mode-map))
  (setq truncate-lines t))

(define-derived-mode shanks-debug-view-mode special-mode "Shanks-Debug"
  "The state of a Pony program stopped in the debugger.
\\{shanks-debug-stopped-mode-map}"
  (set-keymap-parent shanks-debug-view-mode-map
                     (make-composed-keymap shanks-debug-stopped-mode-map special-mode-map))
  (setq truncate-lines t))

(provide 'shanks-debug)

;;; shanks-debug.el ends here
