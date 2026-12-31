(in-package #:basic-editor-morph-app)

(defun %gtk4-shell-registered-p ()
  (eq *standalone-shell-fn* #'basic-editor-morph::run-gtk4-editor-shell))

(defun main (&optional (argv (uiop:command-line-arguments)))
  (let* ((file-arg (first argv))
         (morph (make-instance 'basic-editor-morph)))
    (setf (editor-morph-host-ops morph) (make-standalone-host-ops morph))
    (when (and file-arg (probe-file file-arg))
      (buffer-set-text (editor-morph-buffer morph)
                       (%read-file-utf8 file-arg)
                       :file-path (namestring (truename file-arg))))
    (unless (%gtk4-shell-registered-p)
      (let ((prev-save (basic-editor-morph::%on-save-hook morph))
            (prev-open (basic-editor-morph::%on-open-hook morph)))
        (setf (basic-editor-morph::%on-save-hook morph)
              (lambda (m buf)
                (%save-buffer-to-host
                 m buf
                 :on-complete (lambda (path)
                                (when (functionp prev-save)
                                  (funcall prev-save m buf))
                                path))))
        (setf (basic-editor-morph::%on-open-hook morph)
              (lambda (m buf)
                (%open-file-into-editor
                 m buf
                 (lambda (path)
                   (when (functionp prev-open)
                     (funcall prev-open m buf))
                   path))))))
    (run-standalone-editor-shell morph)))
