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

(test ctrl-q-dirty-buffer-prompts-and-respects-cancel-and-discard
  "Verify Ctrl+Q guards modified buffers across headless/custom host-ops."
  (let* ((morph (make-instance 'basic-editor-morph:basic-editor-morph))
         (buf (basic-editor-morph:editor-morph-buffer morph))
         (confirm-calls 0)
         (quit-calls 0)
         (discard-answer nil))
    (basic-editor-morph:buffer-set-text buf "draft" :mark-modified-p t)
    (setf (basic-editor-morph:editor-morph-host-ops morph)
          (basic-editor-morph:make-editor-host-ops
           :confirm-discard-fn (lambda (_prompt cb)
                                 (incf confirm-calls)
                                 (funcall cb discard-answer))
           :quit-fn (lambda () (incf quit-calls))))

    ;; Cancel keeps buffer dirty and does not quit
    (setf discard-answer nil)
    (is-true (basic-editor-morph:editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 1 confirm-calls))
    (is (= 0 quit-calls))
    (is-true (basic-editor-morph:buffer-modified-p buf))

    ;; Discard proceeds to host-quit
    (setf discard-answer t)
    (is-true (basic-editor-morph:editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 2 confirm-calls))
    (is (= 1 quit-calls))))

(test ctrl-q-clean-buffer-quits-without-prompt
  "Verify Ctrl+Q skips confirm-discard when the buffer is clean."
  (let* ((morph (make-instance 'basic-editor-morph:basic-editor-morph))
         (confirm-calls 0)
         (quit-calls 0))
    (setf (basic-editor-morph:editor-morph-host-ops morph)
          (basic-editor-morph:make-editor-host-ops
           :confirm-discard-fn (lambda (_prompt cb)
                                 (incf confirm-calls)
                                 (funcall cb nil))
           :quit-fn (lambda () (incf quit-calls))))

    (is-true (basic-editor-morph:editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 0 confirm-calls))
    (is (= 1 quit-calls))))

(test gtk4-quit-fn-preapproves-close-request-once
  "Verify GTK4 quit-fn sets close-approved-p so close-request does not double-prompt."
  (let* ((pkg (find-package '#:basic-editor-morph))
         (host-sym (and pkg (find-symbol "GTK4-EDITOR-HOST" pkg)))
         (host-class (and host-sym (find-class host-sym nil)))
         (make-ops-fn (and pkg (find-symbol "%MAKE-GTK4-HOST-OPS" pkg)))
         (approved-fn (and pkg (find-symbol "GTK4-HOST-CLOSE-APPROVED-P" pkg))))
    (when (and host-class
               make-ops-fn (fboundp make-ops-fn)
               approved-fn (fboundp approved-fn))
      (let* ((morph (make-instance 'basic-editor-morph:basic-editor-morph))
             (buf (basic-editor-morph:editor-morph-buffer morph))
             (host (make-instance host-class :morph morph))
             (close-calls 0)
             (confirm-calls 0))
        (basic-editor-morph:buffer-set-text buf "unsaved" :mark-modified-p t)
        (setf (basic-editor-morph:editor-morph-host-ops morph)
              (funcall make-ops-fn host morph))
        (setf (basic-editor-morph::editor-host-ops-confirm-discard-fn
               (basic-editor-morph:editor-morph-host-ops morph))
              (lambda (_prompt cb)
                (incf confirm-calls)
                (funcall cb nil)))
        (let* ((ops (basic-editor-morph:editor-morph-host-ops morph))
               (orig-quit (basic-editor-morph::editor-host-ops-quit-fn ops)))
          (setf (basic-editor-morph::editor-host-ops-quit-fn ops)
                (lambda ()
                  (incf close-calls)
                  (funcall orig-quit))))
        (is-false (funcall approved-fn host))
        (basic-editor-morph:host-quit (basic-editor-morph:editor-morph-host-ops morph))
        (is (= 1 close-calls))
        (is-true (funcall approved-fn host))
        (is (= 0 confirm-calls))))))

(test ctrl-q-clean-buffer-quits-without-prompt
  "Verify Ctrl+Q skips confirm-discard when the buffer is clean."
  (let* ((morph (make-instance 'bm:basic-editor-morph))
         (confirm-calls 0)
         (quit-calls 0))
    (setf (bm:editor-morph-host-ops morph)
          (bm:make-editor-host-ops
           :confirm-discard-fn (lambda (_prompt cb)
                                 (incf confirm-calls)
                                 (funcall cb nil))
           :quit-fn (lambda () (incf quit-calls))))

    (is-true (bm:editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 0 confirm-calls))
    (is (= 1 quit-calls))))

(test gtk4-quit-fn-preapproves-close-request-once
  "Verify GTK4 quit-fn sets close-approved-p so close-request does not double-prompt."
  (let ((host-class (find-class 'bm::gtk4-editor-host nil)))
    (when host-class
      (let* ((morph (make-instance 'bm:basic-editor-morph))
             (buf (bm:editor-morph-buffer morph))
             (host (make-instance host-class :morph morph))
             (close-calls 0)
             (confirm-calls 0))
        (bm:buffer-set-text buf "unsaved" :mark-modified-p t)
        (setf (bm:editor-morph-host-ops morph)
              (bm::%make-gtk4-host-ops host morph))
        (setf (bm::editor-host-ops-confirm-discard-fn (bm:editor-morph-host-ops morph))
              (lambda (_prompt cb)
                (incf confirm-calls)
                (funcall cb nil)))
        (let ((orig-quit (bm::editor-host-ops-quit-fn (bm:editor-morph-host-ops morph))))
          (setf (bm::editor-host-ops-quit-fn (bm:editor-morph-host-ops morph))
                (lambda ()
                  (incf close-calls)
                  (funcall orig-quit))))
        (is-false (bm::gtk4-host-close-approved-p host))
        (bm:host-quit (bm:editor-morph-host-ops morph))
        (is (= 1 close-calls))
        (is-true (bm::gtk4-host-close-approved-p host))
        (is (= 0 confirm-calls))))))
