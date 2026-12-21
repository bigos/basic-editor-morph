(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(test offscreen-snapshot-dimensions
      (let ((m (make-instance 'basic-editor-morph)))
        (buffer-set-text (editor-morph-buffer m) (format nil "line 1~%line 2"))
        (multiple-value-bind (w h)
            (mc:capture-snapshot
             (lambda (_surface _w _h)
               (declare (ignore _surface _w _h))
               (render-editor-content m))
             :width 320
             :height 160)
          (is (= 320 w))
          (is (= 160 h)))))
