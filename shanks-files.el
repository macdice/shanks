;;; shanks-files.el --- Pony's files package, in Emacs Lisp  -*- lexical-binding: t -*-

;;; Commentary:

;; ponyc's `files' package is built on C calls (open, read, lseek...).
;; This file implements its core in Lisp so that programs can read and
;; write files: FileAuth, FilePath, File, FileLines, Path, CreateFile,
;; OpenFile and the error primitives.  Anything else in the package
;; (Directory, FileInfo, FileMode, FileCaps...) comes from ponyc's
;; source when PONYPATH points at it.
;;
;; A File holds the file's bytes in memory and writes them back on
;; flush() or dispose(), which is fine for the files programs usually
;; handle.

;;; Code:

(require 'shanks-match)
(require 'cl-lib)
(require 'shanks-runtime)
(require 'shanks-builtin)

(push '(FileErrNo . (union (nom FileOK nil) (nom FileError nil) (nom FileEOF nil)
                           (nom FileBadFileNumber nil) (nom FileExists nil)
                           (nom FilePermissionDenied nil)))
      shanks-native-aliases)

(shanks-deftype (FileOK FileError FileEOF FileBadFileNumber FileExists FilePermissionDenied)
  "The values of FileErrNo."
  :primitive t :package "files"
  (fun string () (shanks-string (symbol-name this-type)))
  (fun eq (that) (eq self that)))

(defun shanks--text (s) (shanks-string-text s))

;;; FileAuth

(shanks-deftype FileAuth
  :package "files"
  (new create (from) (ignore from) (make-shanks-nat :type 'FileAuth)))

;;; FilePath: data is the absolute path as a Lisp string.

(defun shanks--file-path (path)
  (make-shanks-nat :type 'FilePath :data (directory-file-name (expand-file-name path))))

(defsubst shanks--fp (fp) (shanks-nat-data fp))

(shanks-deftype FilePath
  :package "files"
  :fields (lambda (fp name)
            (shanks-case name
              ('path (shanks-string (shanks--fp fp)))
              ('caps (let ((e (shanks-find-entity 'FileCaps)))
                       (and e (let ((c (shanks-construct e 'create nil nil nil)))
                                (when (shanks-has-method-p c 'all)
                                  (shanks-call-method c 'all nil nil))
                                c))))
              (_ nil)))
  (new create (base path &optional caps) (ignore base caps) (shanks--file-path (shanks--text path)))
  (new from (base path &optional caps)
    (ignore caps)
    (shanks--file-path (expand-file-name (shanks--text path)
                                         (file-name-as-directory (shanks--fp base)))))
  (new mkdtemp (base &optional prefix caps)
    (ignore caps)
    (let ((dir (if (eq (shanks-nat-type base) 'FilePath) (shanks--fp base) temporary-file-directory)))
      (shanks--file-path (make-temp-file (expand-file-name (if prefix (shanks--text prefix) "") dir) t))))

  (fun join (path &optional caps)
    (ignore caps)
    (shanks--file-path (expand-file-name (shanks--text path) (file-name-as-directory (shanks--fp self)))))
  (fun exists () (shanks-bool (file-exists-p (shanks--fp self))))
  (fun canonical ()
    (if (file-exists-p (shanks--fp self))
        (shanks--file-path (file-truename (shanks--fp self)))
      (shanks-pony-error)))
  (fun mkdir (&optional must_create)
    (let ((dir (shanks--fp self)))
      (if (file-directory-p dir) (not must_create)
        (condition-case nil (progn (make-directory dir t) t) (error nil)))))
  (fun remove ()
    (let ((p (shanks--fp self)))
      (condition-case nil
          (progn (if (file-directory-p p) (delete-directory p t) (delete-file p)) t)
        (error nil))))
  (fun rename (new_path)
    (condition-case nil (progn (rename-file (shanks--fp self) (shanks--fp new_path) t) t)
      (error nil)))
  (fun touch ()
    (condition-case nil
        (progn (unless (file-exists-p (shanks--fp self))
                 (let ((coding-system-for-write 'binary))
                   (write-region "" nil (shanks--fp self) nil 'quiet)))
               (set-file-times (shanks--fp self))
               t)
      (error nil)))
  (fun string () (shanks-string (shanks--fp self))))

;;; FileInfo

(defun shanks--time-pair (time)
  (let ((secs (float-time time)))
    (shanks-tuple (vector (shanks-num 'I64 (truncate secs))
                          (shanks-num 'I64 (truncate (* 1e9 (- secs (ffloor secs)))))))))

(shanks-deftype FileInfo
  :package "files"
  :fields (lambda (info name)
            (let ((data (shanks-nat-data info)))
              (if (plist-member data name)
                  (let ((v (plist-get data name)))
                    ;; A false Bool must still count as a field.
                    (if (null v) (cons :value nil) v))
                nil)))
  (new create (from)
    (let* ((path (shanks--fp from))
           (attrs (file-attributes path 'integer)))
      (unless attrs (shanks-pony-error))
      (let ((type (file-attribute-type attrs))
            (broken (and (stringp (file-attribute-type attrs))
                         (not (file-exists-p (file-truename path))))))
        (make-shanks-nat
         :type 'FileInfo
         :data (list 'filepath from
                     'hard_links (shanks-num 'U32 (file-attribute-link-number attrs))
                     'device (shanks-num 'U64 (or (file-attribute-device-number attrs) 0))
                     'inode (shanks-num 'U64 (or (file-attribute-inode-number attrs) 0))
                     'uid (shanks-num 'U32 (file-attribute-user-id attrs))
                     'gid (shanks-num 'U32 (file-attribute-group-id attrs))
                     'size (shanks-usize (file-attribute-size attrs))
                     'access_time (shanks--time-pair (file-attribute-access-time attrs))
                     'modified_time (shanks--time-pair (file-attribute-modification-time attrs))
                     'change_time (shanks--time-pair (file-attribute-status-change-time attrs))
                     'file (null type)
                     'directory (eq type t)
                     'pipe (string-prefix-p "p" (file-attribute-modes attrs))
                     'symlink (stringp type)
                     'broken broken))))))

;;; File: data is a plist.

(defun shanks--file-read-bytes (path)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'binary))
      (insert-file-contents-literally path))
    (buffer-string)))

(defun shanks--make-file (fp writeable)
  (let* ((path (shanks--fp fp))
         (exists (file-exists-p path))
         (ok (cond ((file-directory-p path) nil)
                   (writeable (or (and exists (file-writable-p path))
                                  (and (not exists) (file-writable-p path))))
                   (t (and exists (file-readable-p path))))))
    (make-shanks-nat
     :type 'File
     :data (list :path fp :writeable writeable :valid ok
                 :errno (shanks-native-primitive (if ok 'FileOK 'FileError))
                 :bytes (if (and ok exists) (shanks--file-read-bytes path) (unibyte-string))
                 :pos 0 :dirty (and ok writeable (not exists))))))

(defmacro shanks--f (file key) `(plist-get (shanks-nat-data ,file) ,key))
(defun shanks--fset (file key value)
  (setf (shanks-nat-data file) (plist-put (shanks-nat-data file) key value)))

(defun shanks--file-or-error (file)
  (if (shanks--f file :valid) file (shanks--f file :errno)))
(shanks-deftype CreateFile
  :primitive t
  :package "files"
  (fun apply (from) (shanks--file-or-error (shanks--make-file from t))))
(shanks-deftype OpenFile
  :primitive t
  :package "files"
  (fun apply (from) (shanks--file-or-error (shanks--make-file from nil))))

(defun shanks--file-take (self len)
  "Up to LEN bytes from the current position, advancing past them."
  (let* ((bytes (shanks--f self :bytes))
         (pos (shanks--f self :pos))
         (end (min (length bytes) (+ pos len))))
    (shanks--fset self :pos end)
    (when (and (= pos end) (> len 0))
      (shanks--fset self :errno (shanks-native-primitive 'FileEOF)))
    (substring bytes pos end)))

(defun shanks--file-put (self data)
  (if (not (and (shanks--f self :valid) (shanks--f self :writeable)))
      nil
    (let* ((new (shanks-byteseq-bytes data))
           (bytes (shanks--f self :bytes))
           (pos (shanks--f self :pos)))
      (shanks--fset self :bytes
                    (concat (substring bytes 0 (min pos (length bytes)))
                            (make-string (max 0 (- pos (length bytes))) 0)
                            new
                            (if (< (+ pos (length new)) (length bytes))
                                (substring bytes (+ pos (length new)))
                              "")))
      (shanks--fset self :pos (+ pos (length new)))
      (shanks--fset self :dirty t)
      t)))

(defun shanks--file-flush (self)
  (when (and (shanks--f self :valid) (shanks--f self :dirty))
    (let ((coding-system-for-write 'binary))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert (shanks--f self :bytes))
        (write-region (point-min) (point-max) (shanks--fp (shanks--f self :path)) nil 'quiet)))
    (shanks--fset self :dirty nil))
  t)

(shanks-deftype File
  :package "files"
  :fields (lambda (file name)
            (shanks-case name
              ('path (shanks--f file :path))
              ('writeable (shanks--f file :writeable))
              (_ nil)))
  (new create (from) (shanks--make-file from t))
  (new open (from) (shanks--make-file from nil))
  (fun errno () (shanks--f self :errno))
  (fun clear_errno () (shanks--fset self :errno (shanks-native-primitive 'FileOK)) shanks-none)
  (fun valid () (shanks-bool (shanks--f self :valid)))
  (fun read (len)
    (shanks-make-array '((nom U8 nil))
                       (cl-map 'vector (lambda (b) (shanks-num 'U8 b))
                               (shanks--file-take self (shanks--usize-arg len)))))
  (fun read_string (len) (shanks-str--make (shanks--file-take self (shanks--usize-arg len))))
  (fun write (data) (shanks-bool (shanks--file-put self data)))
  (fun queue (data) (shanks--file-put self data) shanks-none)
  (fun print (data)
    (shanks-bool (and (shanks--file-put self data)
                      (shanks--file-put self (shanks-string "\n")))))
  (fun writev (data) (shanks-bool (cl-every (lambda (d) (shanks--file-put self d)) (shanks-iter-to-list data))))
  (fun queuev (data) (dolist (d (shanks-iter-to-list data)) (shanks--file-put self d)) shanks-none)
  (fun printv (data)
    (shanks-bool (cl-every (lambda (d) (and (shanks--file-put self d)
                                            (shanks--file-put self (shanks-string "\n"))))
                           (shanks-iter-to-list data))))
  (fun flush () (shanks--file-flush self))
  (fun sync () (shanks--file-flush self) shanks-none)
  (fun datasync () (shanks--file-flush self) shanks-none)
  (fun dispose ()
    (shanks--file-flush self)
    (shanks--fset self :valid nil)
    shanks-none)
  (fun position () (shanks-usize (shanks--f self :pos)))
  (fun size () (shanks-usize (length (shanks--f self :bytes))))
  (fun seek_start (offset) (shanks--fset self :pos (shanks--usize-arg offset)) shanks-none)
  (fun seek_end (offset)
    (shanks--fset self :pos (max 0 (- (length (shanks--f self :bytes)) (shanks--usize-arg offset))))
    shanks-none)
  (fun seek (offset)
    (shanks--fset self :pos (max 0 (+ (shanks--f self :pos) (shanks-int-value offset))))
    shanks-none)
  (fun set_length (len)
    (if (not (shanks--f self :writeable)) nil
      (let* ((n (shanks--usize-arg len)) (bytes (shanks--f self :bytes)))
        (shanks--fset self :bytes (if (<= n (length bytes)) (substring bytes 0 n)
                                    (concat bytes (make-string (- n (length bytes)) 0))))
        (shanks--fset self :dirty t)
        t)))
  (fun lines () (shanks--file-lines self)))

;;; FileLines

(defun shanks--file-lines (file)
  (let ((rest (substring (shanks--f file :bytes) (shanks--f file :pos))))
    (shanks--fset file :pos (length (shanks--f file :bytes)))
    (let ((lines (split-string rest "\n")))
      ;; A final newline does not start another line.
      (when (and lines (equal (car (last lines)) "")) (setq lines (butlast lines)))
      (setq lines (mapcar (lambda (l) (if (string-suffix-p "\r" l) (substring l 0 -1) l)) lines))
      (make-shanks-nat :type 'FileLines :data (list lines)))))

(shanks-deftype FileLines
  :package "files"
  (new create (file &optional min_read_size) (ignore min_read_size) (shanks--file-lines file))
  (fun has_next () (shanks-bool (car (shanks-nat-data self))))
  (fun next ()
    (let ((lines (car (shanks-nat-data self))))
      (if lines
          (progn (setcar (shanks-nat-data self) (cdr lines)) (shanks-str--make (car lines)))
        (shanks-pony-error))))
  (fun values () self))

;;; Path

(defun shanks--clean-path (path)
  "Remove . and .. and repeated separators from PATH, as Path.clean does."
  (if (string= path "") "."
    (let* ((abs (string-prefix-p "/" path))
           (parts nil))
      (dolist (p (split-string path "/" t))
        (cond ((string= p "."))
              ((string= p "..")
               (if (and parts (not (string= (car parts) ".."))) (pop parts)
                 (unless abs (push ".." parts))))
              (t (push p parts))))
      (let ((joined (string-join (nreverse parts) "/")))
        (cond (abs (concat "/" joined))
              ((string= joined "") ".")
              (t joined))))))



(shanks-deftype Path
  :primitive t
  :package "files"
  (fun base (path &optional (with_ext t))
    (let ((b (file-name-nondirectory (shanks--text path))))
      (shanks-string (if with_ext b (file-name-sans-extension b)))))
  (fun sep () (shanks-string "/"))
  (fun is_sep (c) (eq (shanks-int-value c) ?/))
  (fun list_sep () (shanks-string ":"))
  (fun is_list_sep (c) (eq (shanks-int-value c) ?:))
  (fun is_abs (path) (shanks-bool (string-prefix-p "/" (shanks--text path))))
  (fun clean (path) (shanks-string (shanks--clean-path (shanks--text path))))
  (fun normcase (path) path)
  (fun to_os (path) path)
  (fun volume (_path) (shanks-string ""))
  (fun cwd () (shanks-string (directory-file-name (expand-file-name default-directory))))
  (fun abs (path)
    (shanks-string (shanks--clean-path (expand-file-name (shanks--text path)))))
  (fun join (path next_path)
    (let ((a (shanks--text path)) (b (shanks--text next_path)))
      (shanks-string (shanks--clean-path
                      (cond ((string= a "") b)
                            ((string-prefix-p "/" b) b)
                            (t (concat a "/" b)))))))
  (fun rel (to target)
    (shanks-string (directory-file-name
                    (file-relative-name (expand-file-name (shanks--text target))
                                        (expand-file-name (shanks--text to))))))
  (fun split (path)
    (let ((p (shanks--text path)))
      (shanks-tuple (vector (shanks-string (directory-file-name (or (file-name-directory p) "")))
                            (shanks-string (file-name-nondirectory p))))))
  (fun dir (path)
    (let ((d (file-name-directory (shanks--text path))))
      (shanks-string (if d (shanks--clean-path d) "."))))
  (fun ext (path)
    (shanks-string (or (file-name-extension (shanks--text path)) "")))
  (fun canonical (path)
    (let ((p (expand-file-name (shanks--text path))))
      (if (file-exists-p p) (shanks-string (file-truename p)) (shanks-pony-error))))
  (fun split_list (path)
    (shanks--string-array (mapcar (lambda (s) (encode-coding-string s 'utf-8))
                                  (split-string (shanks--text path) ":" t))))
  (fun random (&optional len)
    (shanks-string (substring (md5 (format "%s%s" (random) (float-time)))
                              0 (if len (shanks-int-value len) 6)))))

(provide 'shanks-files)

;;; shanks-files.el ends here
