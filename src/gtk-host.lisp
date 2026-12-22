(defpackage #:basic-editor-morph-app
  (:use #:cl #:basic-editor-morph)
  (:export
   #:make-standalone-host-ops
   #:*standalone-shell-fn*
   #:set-standalone-shell
   #:run-standalone-editor-shell
   #:main))

(in-package #:basic-editor-morph-app)

(defparameter *standalone-shell-fn* nil
  "Optional function (lambda (morph) ...) invoked by RUN-STANDALONE-EDITOR-SHELL.")

(defun set-standalone-shell (fn)
  "Register a concrete display shell (such as a GTK4/Cairo runner)."
  (check-type fn (or null function symbol))
  (setf *standalone-shell-fn* fn))

(defun %read-file-utf8 (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let* ((len (file-length in))
           (buf (make-string (if (integerp len) len 0))))
      (if (plusp (length buf))
          (let ((n (read-sequence buf in)))
            (subseq buf 0 n))
          (with-output-to-string (out)
            (loop for ch = (read-char in nil nil)
                  while ch do (write-char ch out)))))))

(defun %write-file-utf8 (path text)
  (let ((pathname (pathname path)))
    (ensure-directories-exist pathname)
    (with-open-file (out pathname :direction :output
                                  :if-exists :supersede
                                  :if-does-not-exist :create
                                  :external-format :utf-8)
      (write-string (or text "") out))
    (namestring (truename pathname))))

(defun make-standalone-host-ops (morph &key (clipboard-text ""))
  "Build EDITOR-HOST-OPS for standalone CLI/headless runs; swap clipboard/dialog
callbacks in a platform shell when attaching a live GTK4 window."
  (declare (ignore morph))
  (make-headless-editor-host-ops
   :confirm-discard (lambda () t)
   :clipboard-text clipboard-text))

(defun run-standalone-editor-shell (morph)
  "Run the registered standalone display shell, or fall back to a CLI status check."
  (if *standalone-shell-fn*
      (funcall *standalone-shell-fn* morph)
      (progn
        (format t "basic-editor-morph: ~A~%" (editor-morph-status-text morph))
        0)))
