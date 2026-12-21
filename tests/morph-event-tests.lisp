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

(test cursor-roundtrip-trim-scroll-clipboard-and-read-only
  (let* ((ops (make-headless-editor-host-ops :clipboard-text "SEED"))
         (m (make-instance 'basic-editor-morph :host-ops ops))
         (buf (editor-morph-buffer m)))
    ;; Trailing newline cursor round-trips
    (dolist (sample (list "" (format nil "a~%") (format nil "a~%b~%")))
      (buffer-set-text buf sample)
      (let* ((layout (compute-editor-layout sample :wrap-mode :wrap :wrap-column 80))
             (len (buffer-length buf)))
        (multiple-value-bind (r c) (pos-to-row-col layout len)
          (is (= len (row-col-to-pos layout r c))))))

    ;; :trim mode horizontal scrolling
    (setf (editor-morph-wrap-mode m) :trim)
    (buffer-set-text buf (make-string 160 :initial-element #\x))
    (editor-handle-scroll m 2 0)
    (is (> (editor-morph-first-col m) 0))

    ;; Clipboard copy / cut / paste
    (buffer-set-text buf "hello world")
    (setf (buffer-selection-anchor buf) 0
          (buffer-cursor-pos buf) 5)
    (editor-copy m)
    (host-clipboard-get ops (lambda (txt) (is (string= "hello" txt))))
    (editor-cut m)
    (is (string= " world" (buffer-string buf)))
    (editor-move-doc-end m)
    (editor-paste m)
    (is (string= " worldhello" (buffer-string buf)))

    ;; Read-only blocks mutations
    (setf (editor-morph-read-only-p m) t)
    (editor-handle-key m "!" "exclam" 0 '())
    (is (string= " worldhello" (buffer-string buf)))
    (editor-cut m)
    (is (string= " worldhello" (buffer-string buf)))))
