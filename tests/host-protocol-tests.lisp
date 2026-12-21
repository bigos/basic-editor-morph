(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(test host-dialogs-complete-through-callbacks
  (let ((confirm-callback nil)
        (open-callback nil)
        (save-callback nil)
        (confirmed-p nil)
        (opened-path nil)
        (saved-path nil)
        (save-options nil))
    (let ((ops (make-editor-host-ops
                :confirm-discard-fn
                (lambda (prompt callback)
                  (is (string= "Discard changes?" prompt))
                  (setf confirm-callback callback))
                :open-dialog-fn
                (lambda (callback)
                  (setf open-callback callback))
                :save-dialog-fn
                (lambda (callback &key title initial-folder initial-file)
                  (setf save-callback callback
                        save-options (list title initial-folder initial-file))))))
      (host-confirm-discard
       ops
       "Discard changes?"
       (lambda (value) (setf confirmed-p value)))
      (host-open-dialog
       ops
       (lambda (path) (setf opened-path path)))
      (host-save-dialog
       ops
       (lambda (path) (setf saved-path path))
       :title "Save Document"
       :initial-folder "/tmp"
       :initial-file "draft.txt")

      (is (functionp confirm-callback))
      (is (functionp open-callback))
      (is (functionp save-callback))
      (is (null confirmed-p))
      (is (null opened-path))
      (is (null saved-path))
      (is (equal '("Save Document" "/tmp" "draft.txt") save-options))

      (funcall confirm-callback t)
      (funcall open-callback "/tmp/open.txt")
      (funcall save-callback "/tmp/saved.txt")

      (is (not (null confirmed-p)))
      (is (string= "/tmp/open.txt" opened-path))
      (is (string= "/tmp/saved.txt" saved-path)))))

(test headless-host-completes-dialogs-immediately
  (let ((ops (make-headless-editor-host-ops)))
    (host-confirm-discard ops
                          "Discard changes?"
                          (lambda (value) (is (not (null value)))))
    (host-open-dialog ops (lambda (path) (is (null path))))
    (host-save-dialog ops (lambda (path) (is (null path))))))
