(in-package #:basic-editor-morph-app)

(defun %save-buffer-to-host (morph buf &optional on-complete)
  (let* ((ops (editor-morph-host-ops morph))
         (existing (buffer-file-path buf)))
    (flet ((save-to-path (path)
             (let ((saved-path
                     (when path
                       (handler-case
                           (let ((result (%write-file-utf8 path (buffer-string buf))))
                             (when result
                               (setf (buffer-file-path buf) result
                                     (buffer-modified-p buf) nil)
                               result))
                         (error (err)
                           (format *error-output*
                                   "~&[basic-editor-morph] Failed to save ~A: ~A~%"
                                   path
                                   err)
                           nil)))))
               (when (and saved-path on-complete)
                 (funcall on-complete saved-path))
               saved-path)))
      (if existing
          (save-to-path existing)
          (host-save-dialog ops
                            #'save-to-path
                            :initial-file "untitled.txt")))))

(defun main (&optional (argv (uiop:command-line-arguments)))
  (let* ((file-arg (first argv))
         (morph (make-instance 'basic-editor-morph)))
    (setf (editor-morph-host-ops morph) (make-standalone-host-ops morph))
    (when (and file-arg (probe-file file-arg))
      (buffer-set-text (editor-morph-buffer morph)
                       (%read-file-utf8 file-arg)
                       :file-path (namestring (truename file-arg))))
    (setf (basic-editor-morph::%on-save-hook morph)
          (lambda (m buf)
            (%save-buffer-to-host m buf)))
    (run-standalone-editor-shell morph)))
