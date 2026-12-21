(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(test buffer-insert-undo-redo-and-selection
      (let ((buf (make-editor-buffer :text "hello")))
        (setf (buffer-cursor-pos buf) 5)
        (buffer-insert buf " world")
        (is (string= "hello world" (buffer-string buf)))
        (is (buffer-modified-p buf))
        (setf (buffer-selection-anchor buf) 6
              (buffer-cursor-pos buf) 11)
        (is (string= "world" (buffer-selected-text buf)))
        (buffer-insert buf "lisp")
        (is (string= "hello lisp" (buffer-string buf)))
        (is (buffer-undo buf))
        (is (string= "hello world" (buffer-string buf)))
        (is (buffer-redo buf))
        (is (string= "hello lisp" (buffer-string buf)))))
