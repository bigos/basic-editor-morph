(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(test multi-instance-isolation-and-find-mode
      (let ((m1 (make-instance 'basic-editor-morph))
            (m2 (make-instance 'basic-editor-morph)))
        (buffer-set-text (editor-morph-buffer m1) "one two one")
        (buffer-set-text (editor-morph-buffer m2) "alpha beta")
        (editor-handle-key m1 "" "f" 0 '(:alt))
        (editor-handle-key m1 "o" "o" 0 '())
        (editor-handle-key m1 "n" "n" 0 '())
        (editor-handle-key m1 "e" "e" 0 '())
        (editor-handle-key m1 "" "Return" 0 '())
        (is (string= "one" (buffer-selected-text (editor-morph-buffer m1))))
        (is (null (buffer-selected-text (editor-morph-buffer m2))))
        (is (not (search-active-p (editor-morph-search m2))))))
