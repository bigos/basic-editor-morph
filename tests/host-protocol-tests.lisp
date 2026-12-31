(in-package #:basic-editor-morph-test)

(def-suite host-protocol-suite
  :description "Host protocol and quit-guard tests for basic-editor-morph."
  :in basic-editor-morph-suite)

(in-suite host-protocol-suite)

(defun %real-editor-package ()
  (find "BASIC-EDITOR-MORPH" (list-all-packages) :key #'package-name :test #'string=))

(defun %editor-sym (name &optional (pkg (%real-editor-package)))
  (and pkg (find-symbol name pkg)))

(test ctrl-q-dirty-buffer-prompts-and-respects-cancel-and-discard
  "Verify Ctrl+Q guards modified buffers across headless/custom host-ops."
  (let* ((pkg (%real-editor-package))
         (morph-cls (find-class (%editor-sym "BASIC-EDITOR-MORPH" pkg)))
         (buf-fn (%editor-sym "EDITOR-MORPH-BUFFER" pkg))
         (set-text-fn (%editor-sym "BUFFER-SET-TEXT" pkg))
         (modified-fn (%editor-sym "BUFFER-MODIFIED-P" pkg))
         (host-ops-fn (%editor-sym "EDITOR-MORPH-HOST-OPS" pkg))
         (make-ops-fn (%editor-sym "MAKE-EDITOR-HOST-OPS" pkg))
         (handle-key-fn (%editor-sym "EDITOR-HANDLE-KEY" pkg))
         (morph (make-instance morph-cls))
         (buf (funcall buf-fn morph))
         (confirm-calls 0)
         (quit-calls 0)
         (discard-answer nil))
    (funcall set-text-fn buf "draft" :mark-modified-p t)
    (setf (slot-value morph (%editor-sym "HOST-OPS" pkg))
          (funcall make-ops-fn
                   :confirm-discard-fn (lambda (_prompt cb)
                                         (declare (ignore _prompt))
                                         (incf confirm-calls)
                                         (funcall cb discard-answer))
                   :quit-fn (lambda () (incf quit-calls))))
    (is (not (null (funcall host-ops-fn morph))))

    ;; Cancel keeps buffer dirty and does not quit
    (setf discard-answer nil)
    (is-true (funcall handle-key-fn morph "" "q" 0 '(:ctrl)))
    (is (= 1 confirm-calls))
    (is (= 0 quit-calls))
    (is-true (funcall modified-fn buf))

    ;; Discard proceeds to host-quit
    (setf discard-answer t)
    (is-true (funcall handle-key-fn morph "" "q" 0 '(:ctrl)))
    (is (= 2 confirm-calls))
    (is (= 1 quit-calls))))

(test ctrl-q-clean-buffer-quits-without-prompt
  "Verify Ctrl+Q skips confirm-discard when the buffer is clean."
  (let* ((pkg (%real-editor-package))
         (morph-cls (find-class (%editor-sym "BASIC-EDITOR-MORPH" pkg)))
         (make-ops-fn (%editor-sym "MAKE-EDITOR-HOST-OPS" pkg))
         (handle-key-fn (%editor-sym "EDITOR-HANDLE-KEY" pkg))
         (morph (make-instance morph-cls))
         (confirm-calls 0)
         (quit-calls 0))
    (setf (slot-value morph (%editor-sym "HOST-OPS" pkg))
          (funcall make-ops-fn
                   :confirm-discard-fn (lambda (_prompt cb)
                                         (declare (ignore _prompt))
                                         (incf confirm-calls)
                                         (funcall cb nil))
                   :quit-fn (lambda () (incf quit-calls))))

    (is-true (funcall handle-key-fn morph "" "q" 0 '(:ctrl)))
    (is (= 0 confirm-calls))
    (is (= 1 quit-calls))))

(test gtk4-quit-fn-preapproves-close-request-once
  "Verify GTK4 quit-fn sets close-approved-p so close-request does not double-prompt."
  (let* ((pkg (%real-editor-package))
         (host-sym (%editor-sym "GTK4-EDITOR-HOST" pkg))
         (host-class (and host-sym (find-class host-sym nil)))
         (morph-cls (find-class (%editor-sym "BASIC-EDITOR-MORPH" pkg)))
         (buf-fn (%editor-sym "EDITOR-MORPH-BUFFER" pkg))
         (set-text-fn (%editor-sym "BUFFER-SET-TEXT" pkg))
         (make-ops-fn (%editor-sym "%MAKE-GTK4-HOST-OPS" pkg))
         (approved-fn (%editor-sym "GTK4-HOST-CLOSE-APPROVED-P" pkg))
         (quit-fn (%editor-sym "HOST-QUIT" pkg)))
    (when (and host-class make-ops-fn (fboundp make-ops-fn) approved-fn (fboundp approved-fn))
      (let* ((morph (make-instance morph-cls))
             (buf (funcall buf-fn morph))
             (host (make-instance host-class :morph morph))
             (ops (funcall make-ops-fn host morph))
             (close-calls 0)
             (confirm-calls 0))
        (funcall set-text-fn buf "unsaved" :mark-modified-p t)
        (setf (slot-value morph (%editor-sym "HOST-OPS" pkg)) ops)
        (let ((orig-quit (funcall (%editor-sym "EDITOR-HOST-OPS-QUIT-FN" pkg) ops)))
          (setf (slot-value ops (%editor-sym "QUIT-FN" pkg))
                (lambda ()
                  (incf close-calls)
                  (funcall orig-quit))))
        (setf (slot-value ops (%editor-sym "CONFIRM-DISCARD-FN" pkg))
              (lambda (_prompt cb)
                (declare (ignore _prompt))
                (incf confirm-calls)
                (funcall cb nil)))
        (is-false (funcall approved-fn host))
        (funcall quit-fn ops)
        (is (= 1 close-calls))
        (is-true (funcall approved-fn host))
        (is (= 0 confirm-calls))))))
