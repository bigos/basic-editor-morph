(in-package #:basic-editor-morph)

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
                        (%invalidate-editor-layout morph)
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
