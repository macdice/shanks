;;; shanks-net.el --- TCP sockets for Pony programs run by Shanks  -*- lexical-binding: t -*-

;; Copyright (C) 2011, 2026 Thomas Munro

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Shanks's `net' package (packages/net/net.pony) has the shape of
;; ponyc's, but its sockets are Emacs network processes.  This file
;; provides the `@shanks_tcp_...' functions it calls.  Data and closed
;; connections become messages to the actors that own the sockets, and
;; while any socket is open the scheduler waits for network input when
;; it has nothing else to do, so a server keeps running, as it would
;; under ponyc.

;;; Code:

(require 'cl-lib)
(require 'shanks-runtime)

(declare-function shanks-byteseq-bytes "shanks-builtin" (data))
(declare-function shanks-iter-to-list "shanks-builtin" (iter))

(defvar shanks-net--sockets (make-hash-table)
  "Map from a socket number, a Pony U32, to a plist: :process, :actor
\(the actor that owns it), :pending (data that arrived before the actor
was attached), :listener (the actor, for a listening socket).")

(defvar shanks-net--next 3)

(defvar shanks-net-poll-interval 0.05
  "Seconds to wait for network input when the program is otherwise idle.")

(defun shanks-net-reset ()
  "Close every socket of the last program."
  (maphash (lambda (_fd s)
             (let ((p (plist-get s :process)))
               (when (process-live-p p) (delete-process p))))
           shanks-net--sockets)
  (clrhash shanks-net--sockets)
  (setq shanks-net--next 3))

(defun shanks-net--add (process &rest props)
  (let ((fd shanks-net--next))
    (cl-incf shanks-net--next)
    (process-put process 'shanks-fd fd)
    (puthash fd (append (list :process process) props) shanks-net--sockets)
    fd))

(defun shanks-net--u32 (n) (shanks-num 'U32 n))

(defun shanks-net--host (host)
  (let ((h (shanks--c-string-arg host)))
    (if (string-empty-p h) nil h)))

(defun shanks-net--service (port)
  (let ((p (shanks--c-string-arg port)))
    (if (or (string-empty-p p) (equal p "0")) t
      (if (string-match-p "\\`[0-9]+\\'" p) (string-to-number p) p))))

;;; Callbacks from Emacs

(defun shanks-net--deliver (actor bytes)
  (shanks-call-method actor '_shanks_received
                      (list (shanks-make-array '((nom U8 nil))
                                               (cl-map 'vector (lambda (b) (shanks-num 'U8 b))
                                                       bytes)))
                      nil))

(defun shanks-net--filter (process bytes)
  (let* ((fd (process-get process 'shanks-fd))
         (s (and fd (gethash fd shanks-net--sockets))))
    (when s
      (let ((actor (plist-get s :actor)))
        (if actor
            (shanks-net--deliver actor bytes)
          (puthash fd (plist-put s :pending (concat (plist-get s :pending) bytes))
                   shanks-net--sockets))))))

(defun shanks-net--sentinel (process _event)
  (unless (process-live-p process)
    (let* ((fd (process-get process 'shanks-fd))
           (s (and fd (gethash fd shanks-net--sockets))))
      (when s
        (remhash fd shanks-net--sockets)
        (let ((actor (plist-get s :actor)))
          (when (and actor (not (plist-get s :listener)))
            (shanks-call-method actor '_shanks_closed nil nil)))))))

(defun shanks-net--accepted (server client _message)
  "Called when the listening SERVER process accepts CLIENT."
  (let* ((sfd (process-get server 'shanks-fd))
         (s (and sfd (gethash sfd shanks-net--sockets))))
    (when s
      (set-process-coding-system client 'binary 'binary)
      (let ((fd (shanks-net--add client :pending "")))
        (shanks-call-method (plist-get s :listener) '_shanks_accepted
                            (list (shanks-net--u32 fd)) nil)))))

;;; The C functions

(defun shanks-net--listen (host port listener)
  (condition-case nil
      (let* ((name (format "shanks-listen-%d" shanks-net--next))
             (process (make-network-process
                       :name name :server t
                       :host (or (shanks-net--host host) "0.0.0.0")
                       :service (shanks-net--service port)
                       :family 'ipv4 :coding 'binary :noquery t
                       :filter #'shanks-net--filter
                       :sentinel #'shanks-net--sentinel
                       :log #'shanks-net--accepted)))
        (shanks-net--u32 (shanks-net--add process :listener listener)))
    (error (shanks-net--u32 0))))

(defun shanks-net--listen-port (fd)
  (let ((s (gethash (shanks-int-value fd) shanks-net--sockets)))
    (shanks-net--u32 (or (and s (process-contact (plist-get s :process) :service)) 0))))

(defun shanks-net--attach (fd actor)
  (let* ((fd (shanks-int-value fd))
         (s (gethash fd shanks-net--sockets)))
    (when s
      (let ((pending (plist-get s :pending)))
        (puthash fd (plist-put (plist-put s :actor actor) :pending "") shanks-net--sockets)
        (when (and pending (not (string-empty-p pending)))
          (shanks-net--deliver actor pending))))
    shanks-none))

(defun shanks-net--connect (host port actor)
  (condition-case nil
      (let ((process (make-network-process
                      :name (format "shanks-connection-%d" shanks-net--next)
                      :host (or (shanks-net--host host) "localhost")
                      :service (shanks-net--service port)
                      :coding 'binary :noquery t
                      :filter #'shanks-net--filter
                      :sentinel #'shanks-net--sentinel)))
        (shanks-net--u32 (shanks-net--add process :actor actor)))
    (error (shanks-net--u32 0))))

(defun shanks-net--bytes (data)
  "The bytes of DATA, a ByteSeq or a ByteSeqIter."
  (if (or (shanks-str-p data)
          (and (shanks-nat-p data) (eq (shanks-nat-type data) 'Array)
               (let ((v (car (shanks-nat-data data))))
                 (or (zerop (cdr (shanks-nat-data data)))
                     (not (or (shanks-str-p (aref v 0)) (shanks-nat-p (aref v 0))))))))
      (shanks-byteseq-bytes data)
    (apply #'concat (mapcar #'shanks-byteseq-bytes (shanks-iter-to-list data)))))

(defun shanks-net--send (fd data)
  (let ((s (gethash (shanks-int-value fd) shanks-net--sockets)))
    (and s (process-live-p (plist-get s :process))
         (condition-case nil
             (progn (process-send-string (plist-get s :process) (shanks-net--bytes data)) t)
           (error nil)))))

(defun shanks-net--close (fd)
  (let* ((fd (shanks-int-value fd))
         (s (gethash fd shanks-net--sockets)))
    (when s
      (remhash fd shanks-net--sockets)
      (delete-process (plist-get s :process)))
    shanks-none))

(defun shanks-net--peer (fd)
  (let ((s (gethash (shanks-int-value fd) shanks-net--sockets)))
    (shanks-string
     (if s
         (let ((contact (process-contact (plist-get s :process) t)))
           (format "%s" (or (plist-get contact :remote) (plist-get contact :host) "")))
       ""))))

(puthash "shanks_tcp_listen" #'shanks-net--listen shanks-ffi-functions)
(puthash "shanks_tcp_listen_port" #'shanks-net--listen-port shanks-ffi-functions)
(puthash "shanks_tcp_attach" #'shanks-net--attach shanks-ffi-functions)
(puthash "shanks_tcp_connect" #'shanks-net--connect shanks-ffi-functions)
(puthash "shanks_tcp_send" #'shanks-net--send shanks-ffi-functions)
(puthash "shanks_tcp_close" #'shanks-net--close shanks-ffi-functions)
(puthash "shanks_tcp_peer" #'shanks-net--peer shanks-ffi-functions)

;;; Waiting for the network

(defun shanks-net--poll ()
  "When the program is idle but has open sockets, wait for input.
Return non-nil while sockets are open, so that the program goes on."
  (let ((open nil))
    (maphash (lambda (_fd s) (when (process-live-p (plist-get s :process)) (setq open t)))
             shanks-net--sockets)
    (when open
      (accept-process-output nil shanks-net-poll-interval)
      t)))

(add-hook 'shanks-idle-hooks #'shanks-net--poll t)

(provide 'shanks-net)

;;; shanks-net.el ends here
