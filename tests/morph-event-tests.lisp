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

    (setf (editor-morph-wrap-mode m) :trim)
    (buffer-set-text buf (make-string 160 :initial-element #\x))
    (basic-editor-morph::%invalidate-editor-layout m)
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

(test keybindings-undo-redo-find-escape-and-resize
  (let* ((m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m)))
    ;; Insert and undo/redo via Ctrl-z, Ctrl-Shift-z, Ctrl-y. Consecutive
    ;; single-char inserts coalesce into one undo step, so "ab" undoes to ""
    ;; in one Ctrl-z.
    (editor-handle-key m "a" "a" 0 '())
    (editor-handle-key m "b" "b" 0 '())
    (is (string= "ab" (buffer-string buf)))

    (editor-handle-key m "" "z" 0 '(:ctrl))
    (is (string= "" (buffer-string buf)))

    (editor-handle-key m "" "z" 0 '(:ctrl :shift))
    (is (string= "ab" (buffer-string buf)))

    (editor-handle-key m "" "z" 0 '(:ctrl))
    (is (string= "" (buffer-string buf)))

    (editor-handle-key m "" "y" 0 '(:ctrl))
    (is (string= "ab" (buffer-string buf)))

    ;; Escape exits find mode and restores normal input
    (editor-handle-key m "" "f" 0 '(:alt))
    (is (search-active-p (editor-morph-search m)))
    (editor-handle-key m "b" "b" 0 '())
    (editor-handle-key m "" "Escape" 0 '())
    (is (not (search-active-p (editor-morph-search m))))
    (editor-handle-key m "c" "c" 0 '())
    (is (string= "abc" (buffer-string buf)))

    ;; Resize updates morph extent and wrap-column
    (let ((old-wrap (editor-morph-wrap-column m)))
      (is (editor-handle-resize m 200 180))
      (is (= 200 (bm:x (bm:extent m))))
      (is (= 180 (bm:y (bm:extent m))))
      (is (< (editor-morph-wrap-column m) old-wrap))
      (is (>= (editor-morph-wrap-column m) 10)))))

(test hooks-receive-morph-and-buffer
  (let* ((m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m))
         (changes '())
         (moves '())
         (saves '()))
    (setf (basic-editor-morph::%on-change-hook m)
          (lambda (morph buffer)
            (push (cons morph buffer) changes))
          (basic-editor-morph::%on-cursor-move-hook m)
          (lambda (morph buffer)
            (push (cons morph buffer) moves))
          (basic-editor-morph::%on-save-hook m)
          (lambda (morph buffer)
            (push (cons morph buffer) saves)))

    (editor-handle-key m "x" "x" 0 '())
    (is (= 1 (length changes)))
    (is (eq m (car (first changes))))
    (is (eq buf (cdr (first changes))))

    (editor-handle-key m "" "Left" 0 '())
    (is (= 1 (length moves)))
    (is (eq m (car (first moves))))
    (is (eq buf (cdr (first moves))))

    (editor-handle-key m "" "s" 0 '(:ctrl))
    (is (= 1 (length saves)))
    (is (eq m (car (first saves))))
    (is (eq buf (cdr (first saves))))))

(test ctrl-o-invokes-on-editor-open-hook
  (let* ((m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m))
         (opens '()))
    (setf (basic-editor-morph::%on-open-hook m)
          (lambda (morph buffer)
            (push (cons morph buffer) opens)))
    (is-true (editor-handle-key m "" "o" 0 '(:ctrl)))
    (is (= 1 (length opens)))
    (is (eq m (car (first opens))))
    (is (eq buf (cdr (first opens))))))

(test save-as-updates-file-path-and-calls-save-hook
      (let* ((saved-paths '())
             (dialog-title nil)
             (ops (make-editor-host-ops
                   :save-dialog-fn (lambda (cb &key title initial-folder initial-file)
                                     (declare (ignore initial-folder initial-file))
                                     (setf dialog-title title)
                                     (funcall cb "/tmp/renamed-note.txt"))))
             (m (make-instance 'basic-editor-morph :host-ops ops)))
        (setf (basic-editor-morph::%on-save-hook m)
              (lambda (_morph buffer)
                (push (buffer-file-path buffer) saved-paths)))
        (is-true (editor-handle-key m "" "s" 0 '(:ctrl :shift)))
        (is (string= "Save As" dialog-title))
        (is (string= "/tmp/renamed-note.txt"
                     (buffer-file-path (editor-morph-buffer m))))
        (is (equal '("/tmp/renamed-note.txt") saved-paths))))

(test save-as-cancelled-dialog-does-not-save
  (let* ((buf (make-editor-buffer :text "hello" :file-path "/tmp/orig.txt"))
         (saved-count 0)
         (ops (make-editor-host-ops
               :save-dialog-fn (lambda (cb &key &allow-other-keys)
                                 (funcall cb nil))))
         (m (make-instance 'basic-editor-morph :buffer buf :host-ops ops)))
    (setf (basic-editor-morph::%on-save-hook m)
          (lambda (_morph _buffer) (incf saved-count)))
    (editor-save-as m)
    (is (string= "/tmp/orig.txt" (buffer-file-path buf)))
    (is (= 0 saved-count))))

(test f1-invokes-help-dialog-with-shortcut-spec
  "F1 calls the host help-dialog-fn with a spec whose :SHORTCUTS is
*EDITOR-SHORTCUTS* and whose :TITLE is \"Keyboard Shortcuts\"."
  (let* ((captured-spec nil)
         (ops (make-editor-host-ops
               :help-dialog-fn (lambda (spec)
                                 (setf captured-spec spec))))
         (m (make-instance 'basic-editor-morph :host-ops ops)))
    (is-true (editor-handle-key m "" "F1" 0 '()))
    (is (listp captured-spec))
    (is (string= "Keyboard Shortcuts" (getf captured-spec :title)))
    (is (equal *editor-shortcuts* (getf captured-spec :shortcuts)))
    ;; The spec should be a non-empty list of (binding . description) pairs.
    (is (plusp (length (getf captured-spec :shortcuts))))
    (is (every (lambda (pair) (and (consp pair) (stringp (car pair)) (stringp (cdr pair))))
               (getf captured-spec :shortcuts)))))
