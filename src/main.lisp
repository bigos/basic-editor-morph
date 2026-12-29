(in-package #:basic-editor-morph-app)

(defun %save-buffer-to-host (morph buf &key on-complete force-dialog-p)
  (let* ((ops (editor-morph-host-ops morph))
         (existing (unless force-dialog-p (buffer-file-path buf))))
    (flet ((save-to-path (path)
             (let ((saved-path
                     (when path
                       (handler-case
                           (let ((result (%write-file-utf8 path (buffer-string buf))))
                             (when result
                               (setf (buffer-file-path buf) result)
                               (buffer-mark-saved buf)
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
                            :title (if force-dialog-p "Save As" "Save")
                            :initial-file (or (and (buffer-file-path buf)
                                                   (file-namestring
                                                    (pathname (buffer-file-path buf))))
                                              "untitled.txt"))))))

(defun %open-file-into-editor (morph buf &optional on-complete)
  (let ((ops (editor-morph-host-ops morph)))
    (flet ((pick-and-load ()
             (host-open-dialog
              ops
              (lambda (path)
                (when (and path (probe-file path))
                  (handler-case
                      (let* ((tru (namestring (truename path)))
                             (content (%read-file-utf8 tru)))
                        (buffer-set-text buf content :file-path tru)
                        (basic-editor-morph::%invalidate-editor-layout morph)
                        (when on-complete
                          (funcall on-complete tru))
                        tru)
                    (error (err)
                      (format *error-output*
                              "~&[basic-editor-morph] Failed to open ~A: ~A~%"
                              path
                              err)
                      nil)))))))
      (if (buffer-modified-p buf)
          (host-confirm-discard
           ops
           "Discard unsaved changes before opening another file?"
           (lambda (discard-p)
             (when discard-p
               (pick-and-load))))
          (pick-and-load)))))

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
