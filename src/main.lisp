(in-package #:basic-editor-morph)

(defun %read-file-utf8 (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((buf (make-string (file-length in))))
      (let ((n (read-sequence buf in)))
        (subseq buf 0 n)))))

(defun %write-file-utf8 (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create
                            :external-format :utf-8)
    (write-string text out)))

(defun make-standalone-host-ops (morph)
  (make-editor-host-ops
   :confirm-discard-fn (lambda (_prompt)
                         (declare (ignore _prompt))
                         t)
   :quit-fn (lambda () (uiop:quit 0))
   :save-dialog-fn (lambda (&key initial-file &allow-other-keys)
                     initial-file)))

(defun main (&optional (argv (uiop:command-line-arguments)))
  (let* ((file-arg (first argv))
         (morph (make-instance 'basic-editor-morph)))
    (setf (editor-morph-host-ops morph) (make-standalone-host-ops morph))
    (when (and file-arg (probe-file file-arg))
      (buffer-set-text (editor-morph-buffer morph)
                       (%read-file-utf8 file-arg)
                       :file-path (namestring (truename file-arg))))
    (setf (%on-save-hook morph)
          (lambda (m buf)
            (declare (ignore m))
            (let ((path (or (buffer-file-path buf)
                            (host-save-dialog (editor-morph-host-ops morph)
                                              :initial-file "untitled.txt"))))
              (when path
                (%write-file-utf8 path (buffer-string buf))
                (setf (buffer-file-path buf) (namestring (pathname path))
                      (buffer-modified-p buf) nil)))))
    ;; Hook your GTK4/Cairo window loop here once ready; for now verify CLI launch:
    (format t "basic-editor-morph ready: ~A~%" (editor-morph-status-text morph))
    0))
