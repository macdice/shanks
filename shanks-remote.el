;;; shanks-remote.el --- A shell for Pony programs that use the `remote' package  -*- lexical-binding: t -*-

;; Copyright (C) 2011, 2026 Thomas Munro

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A Pony program that uses the `remote' package (packages/remote) lets
;; other programs send messages to the actors it exposes, over TCP.
;; This file is a shell for such programs, whether ponyc compiled them
;; or Shanks runs them.
;;
;; M-x shanks-remote-connect asks for a host and a port, then opens a
;; buffer where you type Pony.  Each exposed actor is there as a
;; variable that stands for the real one, a proxy: `counter.inc(5)'
;; sends inc(5) to the actor the program calls "counter".  Everything
;; else is evaluated by Shanks, so arguments can be any expression, and
;; `let x = ...' keeps a value for later: `counter.inc(x * 2)'.
;; Replies (from behaviours that take a RemoteReply) and the events the
;; program publishes appear as they arrive.
;;
;; Commands start with a colon: :list shows what the program exposes,
;; :raw sends a line of the protocol as it is, :help says this.
;;
;; In a Pony buffer, M-x shanks-remote-insert-exposure writes the
;; `expose' calls that let a remote shell reach an actor's behaviours.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'subr-x)
(require 'shanks-runtime)
(require 'shanks-parser)

(declare-function shanks-debug-format "shanks-debug" (v &optional depth))
(declare-function shanks-edit--entities "shanks-edit" ())
(declare-function shanks-edit-type-string "shanks-edit" (ty))

(defgroup shanks-remote nil
  "A shell for Pony programs that use the `remote' package."
  :group 'shanks)

(defface shanks-remote-prompt '((t :inherit minibuffer-prompt))
  "Face for the prompt.")
(defface shanks-remote-event '((t :inherit font-lock-constant-face))
  "Face for events the program publishes.")
(defface shanks-remote-reply '((t :inherit font-lock-string-face))
  "Face for replies.")
(defface shanks-remote-error '((t :inherit error))
  "Face for errors.")
(defface shanks-remote-note '((t :inherit shadow))
  "Face for notes from the shell itself.")

(defcustom shanks-remote-default-port "7878"
  "The port `shanks-remote-connect' suggests."
  :type 'string)

(defconst shanks-remote-prompt "pony> ")

;;; State, per shell buffer

(defvar-local shanks-remote--process nil)
(defvar-local shanks-remote--output nil
  "Marker where output goes: the start of the prompt.")
(defvar-local shanks-remote--input nil
  "Marker at the start of the input: the end of the prompt.")
(defvar-local shanks-remote--partial ""
  "The start of a line from the program, whose end has not arrived.")
(defvar-local shanks-remote--actors nil
  "What the program exposes: an alist from actor name to a list of
\(BEHAVIOUR . PARAMETERS) strings.")
(defvar-local shanks-remote--listing nil
  "While a list request runs: (ID SHOW . ACTORS-SO-FAR).")
(defvar-local shanks-remote--requests nil
  "Map from request identifier to a description of the request.")
(defvar-local shanks-remote--next-id 1)
(defvar-local shanks-remote--env nil
  "The scope of what is typed in the shell: proxies and `let's.")
(defvar-local shanks-remote--history nil)
(defvar-local shanks-remote--history-pos -1)

;;; Proxies

(defun shanks-remote--dispatch (proxy name args)
  "Send NAME(ARGS) to the remote actor that PROXY stands for."
  (shanks-let (((buffer . actor) (shanks-nat-data proxy)))
    (unless (buffer-live-p buffer)
      (shanks-fail "the connection for %s has been closed" actor))
    (with-current-buffer buffer
      (let ((behaviours (cdr (assoc actor shanks-remote--actors)))
            (behaviour (symbol-name name)))
        (unless (assoc behaviour behaviours)
          (shanks-fail "%s has no behaviour %s that can be called from here; it has %s"
                       actor behaviour
                       (if behaviours (mapconcat #'car behaviours ", ") "none")))
        (let ((words (mapcar #'shanks-remote--literal args)))
          (shanks-remote--request
           (format "call %s %s%s" actor behaviour
                   (mapconcat (lambda (w) (concat " " w)) words ""))
           (format "%s.%s(%s)" actor behaviour (string-join words ", "))))))
    shanks-none))

(plist-put (shanks-native-type 'RemoteActor) :dispatch #'shanks-remote--dispatch)

(defun shanks-remote--proxy (actor)
  (make-shanks-nat :type 'RemoteActor :data (cons (current-buffer) actor)))

(defun shanks-remote--quote (text)
  (concat "\""
          (replace-regexp-in-string
           "[\"\\\n\r\t]"
           (lambda (c) (shanks-case c ("\"" "\\\"") ("\\" "\\\\") ("\n" "\\n") ("\r" "\\r") (_ "\\t")))
           text t t)
          "\""))

(defun shanks-remote--float (f)
  (cond ((/= f f) "nan")
        ((= f 1.0e+INF) "inf")
        ((= f -1.0e+INF) "-inf")
        (t (let ((s (format "%s" f)))
             (if (string-match-p "[.e]" s) s (concat s ".0"))))))

(defun shanks-remote--literal (v)
  "The Pony value V as a word of the protocol."
  (cond ((eq v t) "true")
        ((null v) "false")
        ((and (shanks-nat-p v) (eq (shanks-nat-type v) 'None)) "None")
        ((shanks-str-p v) (shanks-remote--quote (decode-coding-string (shanks-str-data v) 'utf-8)))
        ((and (consp v) (integerp (cdr v))) (number-to-string (cdr v)))
        ((and (consp v) (floatp (cdr v))) (shanks-remote--float (cdr v)))
        ((integerp v) (number-to-string v))
        ((floatp v) (shanks-remote--float v))
        (t (shanks-fail "a %s cannot be sent to another program: only String, numbers, Bool and None can"
                        (shanks-describe v)))))

;;; Talking to the program

(defun shanks-remote--request (line description)
  "Send LINE, a request without its identifier, described as DESCRIPTION."
  (let ((id (number-to-string shanks-remote--next-id)))
    (cl-incf shanks-remote--next-id)
    (push (cons id description) shanks-remote--requests)
    (shanks-remote--send (concat id " " line))
    id))

(defun shanks-remote--send (line)
  (unless (process-live-p shanks-remote--process)
    (error "Not connected"))
  (process-send-string shanks-remote--process
                       (concat (encode-coding-string line 'utf-8) "\n")))

(defun shanks-remote--filter (process bytes)
  (let ((buffer (process-buffer process)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((lines (split-string (concat shanks-remote--partial bytes) "\n")))
          (setq shanks-remote--partial (car (last lines)))
          (dolist (line (butlast lines))
            (shanks-remote--handle (decode-coding-string (string-trim-right line "\r") 'utf-8))))))))

(defun shanks-remote--sentinel (process _event)
  (unless (process-live-p process)
    (let ((buffer (process-buffer process)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (shanks-remote--print "The connection has closed." 'shanks-remote-note))))))

(defun shanks-remote--describe (id)
  (or (cdr (assoc id shanks-remote--requests)) (concat "request " id)))

(defun shanks-remote--handle (line)
  "Show, or act on, LINE from the program."
  (cond
   ((string-match "\\`\\* hello \\(.*\\)" line)
    (shanks-remote--print (format "Connected (%s)." (match-string 1 line)) 'shanks-remote-note))
   ((string-match "\\`\\* event \\([^ ]+\\) \\(.*\\)" line)
    (shanks-remote--print (format "[%s] %s" (match-string 1 line) (match-string 2 line))
                          'shanks-remote-event))
   ((string-match "\\`\\* error \\(.*\\)" line)
    (shanks-remote--print (match-string 1 line) 'shanks-remote-error))
   ((string-match "\\`\\([^ ]+\\) behaviour \\([^ ]+\\) \\([^(]+\\)(\\(.*\\))\\'" line)
    (when (and shanks-remote--listing (equal (match-string 1 line) (car shanks-remote--listing)))
      (let ((actor (match-string 2 line))
            (entry (cons (match-string 3 line) (match-string 4 line)))
            (actors (cddr shanks-remote--listing)))
        (let ((cell (assoc actor actors)))
          (if cell (setcdr cell (append (cdr cell) (list entry)))
            (setq actors (append actors (list (list actor entry))))))
        (setcdr (cdr shanks-remote--listing) actors))))
   ((string-match "\\`\\([^ ]+\\) ok\\(?: \\(.*\\)\\)?\\'" line)
    (let ((id (match-string 1 line)) (extra (match-string 2 line)))
      (if (and shanks-remote--listing (equal id (car shanks-remote--listing)))
          (shanks-remote--listed)
        (shanks-remote--print (format "%s: ok%s" (shanks-remote--describe id)
                                      (if extra (concat " " extra) ""))
                              'shanks-remote-note))))
   ((string-match "\\`\\([^ ]+\\) reply \\(.*\\)" line)
    (shanks-remote--print (format "%s => %s" (shanks-remote--describe (match-string 1 line))
                                  (match-string 2 line))
                          'shanks-remote-reply))
   ((string-match "\\`\\([^ ]+\\) error \\(.*\\)" line)
    (shanks-remote--print (format "%s: %s" (shanks-remote--describe (match-string 1 line))
                                  (match-string 2 line))
                          'shanks-remote-error))
   (t (shanks-remote--print line))))

(defun shanks-remote--list (show)
  "Ask the program what it exposes; SHOW the answer when it comes."
  (let ((id (number-to-string shanks-remote--next-id)))
    (cl-incf shanks-remote--next-id)
    (setq shanks-remote--listing (cons id (cons show nil)))
    (shanks-remote--send (concat id " list"))))

(defun shanks-remote--listed ()
  "The program has said what it exposes: make proxies for its actors."
  (let ((show (cadr shanks-remote--listing))
        (actors (cddr shanks-remote--listing)))
    (setq shanks-remote--listing nil
          shanks-remote--actors actors)
    (dolist (a actors)
      (shanks-env-define shanks-remote--env (intern (car a)) (shanks-remote--proxy (car a))))
    (if (null actors)
        (shanks-remote--print "The program exposes no actors." 'shanks-remote-note)
      (shanks-remote--print
       (if show
           (mapconcat (lambda (a)
                        (concat (car a) "\n"
                                (mapconcat (lambda (b) (format "  .%s(%s)" (car b) (cdr b)))
                                           (cdr a) "\n")))
                      actors "\n")
         (format "Actors: %s.  :list shows their behaviours."
                 (mapconcat #'car actors ", ")))
       'shanks-remote-note))))

;;; The buffer

(defun shanks-remote--print (text &optional face)
  "Show TEXT above the prompt."
  (let ((inhibit-read-only t)
        (windows (cl-remove-if-not (lambda (w) (>= (window-point w) (point-max)))
                                   (get-buffer-window-list (current-buffer) nil t))))
    (save-excursion
      (goto-char shanks-remote--output)
      ;; The marker advances past the text; window starts do not, so
      ;; the output stays in view.
      (insert (propertize (concat text "\n")
                                         'face face 'read-only t 'front-sticky t
                                         'rear-nonsticky t 'field 'output)))
    (dolist (w windows) (set-window-point w (point-max)))))

(defun shanks-remote--insert-prompt ()
  (let ((inhibit-read-only t))
    (goto-char (point-max))
    (let ((start (point)))
      (insert (propertize shanks-remote-prompt 'face 'shanks-remote-prompt
                          'read-only t 'front-sticky t 'rear-nonsticky t 'field 'prompt))
      (set-marker shanks-remote--output start)
      (set-marker shanks-remote--input (point)))))

(defun shanks-remote-send-input (&optional text)
  "Run the input after the prompt, or TEXT."
  (interactive)
  (let ((input (or text (string-trim (buffer-substring-no-properties shanks-remote--input (point-max))))))
    (let ((inhibit-read-only t))
      (delete-region shanks-remote--input (point-max)))
    (unless (string-empty-p input)
      (push input shanks-remote--history)
      (setq shanks-remote--history-pos -1)
      (shanks-remote--print (concat shanks-remote-prompt input) 'shanks-remote-prompt)
      (shanks-remote--run input))
    (goto-char (point-max))))

(defun shanks-remote--run (input)
  (cond
   ((string-match "\\`:list\\'" input) (shanks-remote--list t))
   ((string-match "\\`:raw \\(.*\\)" input) (shanks-remote--send (match-string 1 input)))
   ((string-match "\\`:help\\'" input)
    (shanks-remote--print
     (concat "Type Pony.  Each actor the program exposes is a variable: counter.inc(5)\n"
             "sends inc(5) to it.  Other expressions run here, in Shanks, and `let'\n"
             "keeps a value.  :list shows what the program exposes; :raw LINE sends a\n"
             "line of the protocol; :help shows this.")
     'shanks-remote-note))
   ((string-prefix-p ":" input)
    (shanks-remote--print (format "Unknown command %s; try :help" input) 'shanks-remote-error))
   (t (shanks-remote--evaluate input))))

(defun shanks-remote--evaluate (source)
  "Evaluate the Pony SOURCE in the shell's scope and show its value."
  (condition-case err
      (let* ((module (shanks-parse-string
                      (concat "primitive _ShanksRemoteShell\n  fun apply() =>\n    "
                              (replace-regexp-in-string "\n" "\n    " source) "\n")
                      "*shell*"))
             (method (car (shanks-entity-method-list (car (shanks-module-entities module)))))
             (body (shanks-method-body method))
             (raised t) (value nil))
        (catch 'shanks-error
          (setq value (catch 'shanks-return (shanks-eval body shanks-remote--env nil)))
          (setq raised nil))
        ;; Messages to local actors run now.
        (shanks-run-scheduler)
        (cond (raised (shanks-remote--print "error" 'shanks-remote-error))
              ((and (shanks-nat-p value) (memq (shanks-nat-type value) '(None RemoteActor)))
               nil)
              ((eq (car-safe body) 'assign) nil)
              (t (shanks-remote--print (format "%s: %s" (shanks-describe value)
                                               (shanks-debug-format value))))))
    (shanks-syntax-error (shanks-remote--print (format "Syntax error: %s" (cadr err))
                                               'shanks-remote-error))
    (shanks-runtime-error (shanks-remote--print (format "Error: %s" (cadr err))
                                                'shanks-remote-error))))

(defun shanks-remote-previous-input ()
  "Replace the input with the previous one from the history."
  (interactive)
  (shanks-remote--history-step 1))

(defun shanks-remote-next-input ()
  "Replace the input with the next one from the history."
  (interactive)
  (shanks-remote--history-step -1))

(defun shanks-remote--history-step (step)
  (let ((pos (+ shanks-remote--history-pos step)))
    (when (and (>= pos -1) (< pos (length shanks-remote--history)))
      (setq shanks-remote--history-pos pos)
      (let ((inhibit-read-only t))
        (delete-region shanks-remote--input (point-max))
        (goto-char (point-max))
        (when (>= pos 0) (insert (nth pos shanks-remote--history)))))))

(defun shanks-remote-completion-at-point ()
  "Complete an actor's name, or one of its behaviours after `.'."
  (when (>= (point) shanks-remote--input)
    (let* ((bounds (or (bounds-of-thing-at-point 'symbol) (cons (point) (point))))
           (start (car bounds))
           (receiver (save-excursion
                       (goto-char start)
                       (and (looking-back "\\_<\\([A-Za-z_][A-Za-z0-9_']*\\)\\." shanks-remote--input)
                            (match-string-no-properties 1)))))
      (list start (cdr bounds)
            (if receiver
                (mapcar #'car (cdr (assoc receiver shanks-remote--actors)))
              (append (mapcar #'car shanks-remote--actors) '(":list" ":raw" ":help")))
            :annotation-function
            (lambda (c)
              (let ((b (and receiver (assoc c (cdr (assoc receiver shanks-remote--actors))))))
                (and b (format "(%s)" (cdr b)))))
            :exclusive 'no))))

(defvar shanks-remote-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'shanks-remote-send-input)
    (define-key map (kbd "M-p") #'shanks-remote-previous-input)
    (define-key map (kbd "M-n") #'shanks-remote-next-input)
    (define-key map (kbd "TAB") #'completion-at-point)
    map))

(define-derived-mode shanks-remote-mode fundamental-mode "Pony-Remote"
  "A shell for a Pony program that exposes actors with the `remote' package.
\\{shanks-remote-mode-map}"
  (setq-local shanks-remote--output (make-marker))
  (set-marker-insertion-type shanks-remote--output t)
  (setq-local shanks-remote--input (make-marker))
  (setq-local shanks-remote--env (shanks-env-new nil))
  (add-hook 'completion-at-point-functions #'shanks-remote-completion-at-point nil t))

;;;###autoload
(defun shanks-remote-connect (host port)
  "Open a shell for the Pony program listening on HOST and PORT."
  (interactive (list (read-string "Host: " "localhost")
                     (read-string "Port: " shanks-remote-default-port)))
  (require 'shanks-debug)
  (let ((buffer (get-buffer-create (format "*pony %s:%s*" host port))))
    (with-current-buffer buffer
      (unless (process-live-p shanks-remote--process)
        (shanks-remote-mode)
        (let ((inhibit-read-only t)) (erase-buffer))
        (shanks-remote--insert-prompt)
        (setq shanks-remote--process
              (make-network-process :name (buffer-name) :buffer buffer
                                    :host host
                                    :service (if (string-match-p "\\`[0-9]+\\'" port)
                                                 (string-to-number port)
                                               port)
                                    :coding 'binary :noquery t
                                    :filter #'shanks-remote--filter
                                    :sentinel #'shanks-remote--sentinel))
        (shanks-remote--list nil)))
    (pop-to-buffer buffer)
    buffer))

;;; Writing the program's side

(defun shanks-remote--argument (type index)
  "Pony that reads argument INDEX of a request as TYPE, or nil if it cannot."
  (let ((name (shanks-case type ((nom n nil) (symbol-name n)))))
    (shanks-case name
      ("String" (format "args.string(%d)?" index))
      ("Bool" (format "args.bool(%d)?" index))
      ("I64" (format "args.i64(%d)?" index))
      ("U64" (format "args.u64(%d)?" index))
      ("F64" (format "args.f64(%d)?" index))
      ("F32" (format "args.f64(%d)?.f32()" index))
      ((:or "I8" "I16" "I32" "I128" "ILong" "ISize")
       (format "args.i64(%d)?.%s()" index (downcase name)))
      ((:or "U8" "U16" "U32" "U128" "ULong" "USize")
       (format "args.u64(%d)?.%s()" index (downcase name)))
      (_ nil))))

(defun shanks-remote-exposure (entity actor-name variable server)
  "Pony that exposes the public behaviours of ENTITY, an actor, as
ACTOR-NAME, calling them on VARIABLE, through the RemoteServer SERVER.
Return a list of lines."
  (let ((lines nil))
    (dolist (m (shanks-entity-method-list entity))
      (let ((name (symbol-name (shanks-method-name m))))
        (when (and (eq (shanks-method-kind m) 'be) (not (string-prefix-p "_" name)))
          (let ((index 0) (args nil) (described nil) (ok t) (partial nil))
            (dolist (p (shanks-method-params m))
              (let ((type (nth 1 p)))
                (if (equal type '(nom RemoteReply nil))
                    (progn (push "reply" args) (push "reply" described))
                  (let ((read (shanks-remote--argument type index)))
                    (if (null read)
                        (setq ok nil)
                      (setq partial t)
                      (push read args)
                      (push (format "%s: %s" (car p) (shanks-edit-type-string type)) described)
                      (cl-incf index))))))
            (if (not ok)
                (push (format "// %s.%s is not exposed: a remote client can only send String, numbers, Bool and RemoteReply."
                              (shanks-entity-name entity) name)
                      lines)
              (push (format "%s.expose(%S, %S, %S," server actor-name name
                            (string-join (nreverse described) ", "))
                    lines)
              (push (format "  {(args: RemoteArgs, reply: RemoteReply)%s => %s.%s(%s) } val)"
                            (if partial " ?" "") variable name
                            (string-join (nreverse args) ", "))
                    lines))))))
    (nreverse lines)))

;;;###autoload
(defun shanks-remote-insert-exposure (actor variable server)
  "Insert the Pony that lets remote clients reach the behaviours of ACTOR.
VARIABLE holds the actor; SERVER is the RemoteServer.  Behaviours whose
arguments a client cannot send are left out, with a comment."
  (interactive
   (let* ((actors (cl-remove-if-not (lambda (e) (eq (shanks-entity-kind e) 'actor))
                                    (mapcar #'cdr (progn (require 'shanks-edit)
                                                         (shanks-edit--entities)))))
          (name (completing-read "Actor: " (mapcar (lambda (e) (symbol-name (shanks-entity-name e)))
                                                   actors)
                                 nil t)))
     (list (cl-find name actors :key (lambda (e) (symbol-name (shanks-entity-name e))) :test #'equal)
           (read-string "Variable holding it: " (downcase name))
           (read-string "RemoteServer variable: " "remote"))))
  (require 'shanks-edit)
  (let ((indent (current-indentation))
        (lines (shanks-remote-exposure actor variable variable server)))
    (unless (bolp) (insert "\n"))
    (dolist (line lines)
      (insert (make-string indent ?\s) line "\n"))))

(provide 'shanks-remote)

;;; shanks-remote.el ends here
