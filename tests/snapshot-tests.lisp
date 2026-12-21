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

(test snapshot-png-writes-nonempty-file
      (let ((m (make-instance 'basic-editor-morph))
            (tmp-path (uiop:tmpize-pathname
                       (merge-pathnames "basic-editor-morph-snap.png"
                                        (uiop:temporary-directory)))))
        (buffer-set-text (editor-morph-buffer m) (format nil "hello~%world"))
        (unwind-protect
             (progn
               (editor-snapshot-png m (namestring tmp-path) :width 320 :height 160)
               (is (probe-file tmp-path))
               (with-open-file (in tmp-path :element-type '(unsigned-byte 8))
                 (is (> (file-length in) 0))))
          (when (probe-file tmp-path)
            (delete-file tmp-path)))))
