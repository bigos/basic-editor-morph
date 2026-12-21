(in-package #:basic-editor-morph)

(defun %save-buffer-to-host (morph buf)
  (let* ((ops (editor-morph-host-ops morph))
         (existing (buffer-file-path buf))
         (chosen (or existing
                     (host-save-dialog ops :initial-file "untitled.txt"))))
    (when chosen
      (let ((saved-path (%write-file-utf8 chosen (buffer-string buf))))
        (setf (buffer-file-path buf) saved-path
              (buffer-modified-p buf) nil)
        saved-path))))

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
            (%save-buffer-to-host m buf)))
    (run-standalone-editor-shell morph)))
