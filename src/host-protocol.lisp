(in-package #:basic-editor-morph)

(defstruct (editor-host-ops (:constructor %make-editor-host-ops))
  (confirm-discard-fn (lambda (prompt callback)
                        (declare (ignore prompt))
                        (funcall callback t))
   :type function)
  (quit-fn (lambda () nil)
   :type function)
  (clipboard-get-fn (lambda (callback)
                      (funcall callback nil))
   :type function)
  (clipboard-set-fn (lambda (text)
                      (declare (ignore text))
                      nil)
   :type function)
  (open-dialog-fn (lambda (callback)
                    (funcall callback nil))
   :type function)
  (save-dialog-fn (lambda (callback &key title initial-folder initial-file)
                      (declare (ignore title initial-folder initial-file))
                      (funcall callback nil))
   :type function)
  (about-dialog-fn (lambda (spec)
                       (declare (ignore spec))
                       nil)
   :type function)
  (help-dialog-fn (lambda (spec)
                    (declare (ignore spec))
                    nil)
   :type function)
  (steal-focus-fn (lambda (morph)
                    (declare (ignore morph))
                    nil)
   :type function))

(defun make-editor-host-ops (&key confirm-discard-fn quit-fn
                                  clipboard-get-fn clipboard-set-fn
                                  open-dialog-fn save-dialog-fn
                                  about-dialog-fn help-dialog-fn
                                  steal-focus-fn)
  "Construct an EDITOR-HOST-OPS port using supplied callbacks or safe defaults.
Confirmation and file-dialog callbacks receive their result asynchronously."
  (let ((base (%make-editor-host-ops)))
    (%make-editor-host-ops
     :confirm-discard-fn (or confirm-discard-fn
                             (editor-host-ops-confirm-discard-fn base))
     :quit-fn (or quit-fn (editor-host-ops-quit-fn base))
     :clipboard-get-fn (or clipboard-get-fn
                           (editor-host-ops-clipboard-get-fn base))
     :clipboard-set-fn (or clipboard-set-fn
                           (editor-host-ops-clipboard-set-fn base))
     :open-dialog-fn (or open-dialog-fn
                         (editor-host-ops-open-dialog-fn base))
     :save-dialog-fn (or save-dialog-fn
                         (editor-host-ops-save-dialog-fn base))
     :about-dialog-fn (or about-dialog-fn
                          (editor-host-ops-about-dialog-fn base))
     :help-dialog-fn (or help-dialog-fn
                         (editor-host-ops-help-dialog-fn base))
     :steal-focus-fn (or steal-focus-fn
                         (editor-host-ops-steal-focus-fn base)))))

(defun make-headless-editor-host-ops (&key (confirm-discard t)
                                           (clipboard-text ""))
  "Create an in-memory host port for headless runs and unit tests."
  (let ((clip (copy-seq (or clipboard-text ""))))
    (%make-editor-host-ops
     :confirm-discard-fn (lambda (prompt callback)
                           (declare (ignore prompt))
                           (funcall callback
                                    (if (functionp confirm-discard)
                                        (funcall confirm-discard)
                                        confirm-discard)))
     :quit-fn (lambda () nil)
     :clipboard-get-fn (lambda (cb)
                         (when (functionp cb)
                           (funcall cb clip)))
     :clipboard-set-fn (lambda (text)
                         (setf clip (if (stringp text) (copy-seq text) "")))
     :open-dialog-fn (lambda (callback)
                       (funcall callback nil))
     :save-dialog-fn (lambda (callback &key &allow-other-keys)
                       (funcall callback nil))
     :about-dialog-fn (lambda (spec) (declare (ignore spec)) nil)
     :help-dialog-fn (lambda (spec) (declare (ignore spec)) nil)
     :steal-focus-fn (lambda (morph) (declare (ignore morph)) nil))))

(defun host-confirm-discard (ops prompt callback)
  (check-type callback function)
  (funcall (editor-host-ops-confirm-discard-fn ops) prompt callback))

(defun host-quit (ops)
  (funcall (editor-host-ops-quit-fn ops)))

(defun host-clipboard-get (ops callback)
  (check-type callback function)
  (funcall (editor-host-ops-clipboard-get-fn ops) callback))

(defun host-clipboard-set (ops text)
  (funcall (editor-host-ops-clipboard-set-fn ops) text))

(defun host-open-dialog (ops callback)
  (check-type callback function)
  (funcall (editor-host-ops-open-dialog-fn ops) callback))

(defun host-save-dialog (ops callback &key title initial-folder initial-file)
  (check-type callback function)
  (funcall (editor-host-ops-save-dialog-fn ops)
           callback
           :title title
           :initial-folder initial-folder
           :initial-file initial-file))

(defun host-about-dialog (ops spec)
  (funcall (editor-host-ops-about-dialog-fn ops) spec))

(defun host-help-dialog (ops spec)
  (funcall (editor-host-ops-help-dialog-fn ops) spec))

(defun host-steal-focus (ops morph)
  (funcall (editor-host-ops-steal-focus-fn ops) morph))
