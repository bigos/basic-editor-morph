(in-package #:basic-editor-morph-test)

(def-suite host-protocol-suite
  :description "Host protocol and quit-guard tests for basic-editor-morph."
  :in basic-editor-morph-suite)

(in-suite host-protocol-suite)

(test ctrl-q-dirty-buffer-prompts-and-respects-cancel-and-discard
  "Verify Ctrl+Q guards modified buffers across headless/custom host-ops."
  (let* ((morph (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer morph))
         (confirm-calls 0)
         (quit-calls 0)
         (discard-answer nil))
    (buffer-set-text buf "draft" :mark-modified-p t)
    (setf (editor-morph-host-ops morph)
          (make-editor-host-ops
           :confirm-discard-fn (lambda (_prompt cb)
                                 (declare (ignore _prompt))
                                 (incf confirm-calls)
                                 (funcall cb discard-answer))
           :quit-fn (lambda () (incf quit-calls))))
    (is (not (null (editor-morph-host-ops morph))))

    ;; Cancel keeps buffer dirty and does not quit
    (setf discard-answer nil)
    (is-true (editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 1 confirm-calls))
    (is (= 0 quit-calls))
    (is-true (buffer-modified-p buf))

    ;; Discard proceeds to host-quit
    (setf discard-answer t)
    (is-true (editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 2 confirm-calls))
    (is (= 1 quit-calls))))

(test ctrl-q-clean-buffer-quits-without-prompt
  "Verify Ctrl+Q skips confirm-discard when the buffer is clean."
  (let* ((morph (make-instance 'basic-editor-morph))
         (confirm-calls 0)
         (quit-calls 0))
    (setf (editor-morph-host-ops morph)
          (make-editor-host-ops
           :confirm-discard-fn (lambda (_prompt cb)
                                 (declare (ignore _prompt))
                                 (incf confirm-calls)
                                 (funcall cb nil))
           :quit-fn (lambda () (incf quit-calls))))

    (is-true (editor-handle-key morph "" "q" 0 '(:ctrl)))
    (is (= 0 confirm-calls))
    (is (= 1 quit-calls))))

(test gtk4-quit-fn-preapproves-close-request-once
  "Verify GTK4 quit-fn sets close-approved-p so close-request does not double-prompt."
  (let* ((morph (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer morph))
         (host (make-instance 'basic-editor-morph::gtk4-editor-host :morph morph))
         (ops (basic-editor-morph::%make-gtk4-host-ops host morph))
         (close-calls 0)
         (confirm-calls 0))
    (buffer-set-text buf "unsaved" :mark-modified-p t)
    (setf (editor-morph-host-ops morph) ops)
    (let ((orig-quit (basic-editor-morph::editor-host-ops-quit-fn ops)))
      (setf (basic-editor-morph::editor-host-ops-quit-fn ops)
            (lambda ()
              (incf close-calls)
              (funcall orig-quit))))
    (setf (basic-editor-morph::editor-host-ops-confirm-discard-fn ops)
          (lambda (_prompt cb)
            (declare (ignore _prompt))
            (incf confirm-calls)
            (funcall cb nil)))
    (is-false (basic-editor-morph::gtk4-host-close-approved-p host))
    (host-quit ops)
    (is (= 1 close-calls))
    (is-true (basic-editor-morph::gtk4-host-close-approved-p host))
    (is (= 0 confirm-calls))))
