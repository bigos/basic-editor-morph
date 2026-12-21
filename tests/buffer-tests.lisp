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

(test buffer-normalization-history-cap-and-multiline-selection
  (let ((buf (make-editor-buffer :text (format nil "a~C~Cb~C~Cc"
                                               #\Return #\Newline
                                               #\Return #\Newline)
                                 :max-undo 2)))
    (is (string= (format nil "a~%b~%c") (buffer-string buf)))
    (buffer-set-text buf (format nil "x~C~Cy" #\Return #\Newline))
    (is (string= (format nil "x~%y") (buffer-string buf)))
    (buffer-set-text buf (format nil "line 1~%line 2~%line 3"))
    (setf (buffer-selection-anchor buf) 5
          (buffer-cursor-pos buf) 13)
    (is (string= (format nil "1~%line 2") (buffer-selected-text buf)))
    (let ((undo-buf (make-editor-buffer :text "seed" :max-undo 2)))
      (dotimes (i 5)
        (setf (buffer-cursor-pos undo-buf) (buffer-length undo-buf))
        (buffer-insert undo-buf (write-to-string i)))
      (let ((undo-steps 0))
        (loop while (buffer-undo undo-buf) do (incf undo-steps))
        (is (<= undo-steps 2))))))
