(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(defmacro %trace-scroll-step (label &body body)
  `(progn
     (format t "~&[STEP] ~A~%" ,label)
     (force-output)
     ,@body))

(test vertical-scroll-clamping-wrap-and-trim
  (let* ((lines (loop for i from 1 to 40 collect (format nil "line ~D" i)))
         (text (format nil "~{~A~^~%~}" lines)))
    (dolist (mode '(:wrap :trim))
      (let* ((m (make-instance 'basic-editor-morph))
             (buf (editor-morph-buffer m)))
        (setf (editor-morph-wrap-mode m) mode)
        (editor-handle-resize m 320 140)
        (buffer-set-text buf text)
        (basic-editor-morph::%invalidate-editor-layout m)
        (multiple-value-bind (_vis-lines _vis-cols max-fl _max-fc)
            (basic-editor-morph::%editor-visible-bounds m)
          (declare (ignore _vis-lines _vis-cols _max-fc))
          ;; Wheel down way past EOF clamps to max-first-line (no orphan 1-line scroll).
          (editor-handle-scroll m 0 500)
          (is (= max-fl (editor-morph-first-line m)))
          ;; Wheel up clamps back to 0.
          (editor-handle-scroll m 0 -500)
          (is (= 0 (editor-morph-first-line m))))))))

(test horizontal-scroll-gating-and-clamping
  (let* ((m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m))
         (long-line (make-string 200 :initial-element #\a)))
    (editor-handle-resize m 240 160)
    (buffer-set-text buf long-line)
    (basic-editor-morph::%invalidate-editor-layout m)

    ;; :wrap mode keeps first-col at 0 even with dx or Shift+wheel.
    (setf (editor-morph-wrap-mode m) :wrap)
    (editor-handle-scroll m 20 0)
    (is (= 0 (editor-morph-first-col m)))
    (editor-handle-scroll m 0 10 '(:shift))
    (is (= 0 (editor-morph-first-col m)))

    ;; :trim mode scrolls horizontally via dx and Shift+wheel, clamped to max-first-col.
    (setf (editor-morph-wrap-mode m) :trim)
    (basic-editor-morph::%invalidate-editor-layout m)
    (multiple-value-bind (_vis-lines _vis-cols _max-fl max-fc)
        (basic-editor-morph::%editor-visible-bounds m)
      (declare (ignore _vis-lines _vis-cols _max-fl))
      (is (> max-fc 0))
      (editor-handle-scroll m 5 0)
      (let ((after-dx (editor-morph-first-col m)))
        (is (> after-dx 0))
        (when (< after-dx max-fc)
          (editor-handle-scroll m 0 5 '(:shift))
          (is (> (editor-morph-first-col m) after-dx))))
      (editor-handle-scroll m 500 0)
      (is (= max-fc (editor-morph-first-col m)))
      (editor-handle-scroll m -500 0)
      (is (= 0 (editor-morph-first-col m))))))

(test resize-and-wrap-toggle-reclamp-offsets
  (let* ((m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m))
         (lines (loop for i from 1 to 25
                      collect (format nil "row-~2,'0D-~A"
                                      i (make-string 90 :initial-element #\z)))))
    (setf (editor-morph-wrap-mode m) :trim)
    (editor-handle-resize m 360 220)
    (buffer-set-text buf (format nil "~{~A~^~%~}" lines))
    (basic-editor-morph::%invalidate-editor-layout m)
    (setf (buffer-cursor-pos buf) 0)
    (editor-handle-scroll m 40 15)
    (is (> (editor-morph-first-line m) 0))
    (is (> (editor-morph-first-col m) 0))

    ;; Growing the window pulls stranded scroll offsets back into bounds.
    (editor-handle-resize m 1200 900)
    (multiple-value-bind (_vis-lines _vis-cols max-fl max-fc)
        (basic-editor-morph::%editor-visible-bounds m)
      (declare (ignore _vis-lines _vis-cols))
      (is (<= (editor-morph-first-line m) max-fl))
      (is (<= (editor-morph-first-col m) max-fc)))

    ;; Toggling back to :wrap resets first-col to 0 and keeps first-line valid.
    (editor-toggle-wrap m)
    (is (eq :wrap (editor-morph-wrap-mode m)))
    (is (= 0 (editor-morph-first-col m)))
    (multiple-value-bind (_vis-lines _vis-cols max-fl _max-fc)
        (basic-editor-morph::%editor-visible-bounds m)
      (declare (ignore _vis-lines _vis-cols _max-fc))
      (is (<= (editor-morph-first-line m) max-fl)))))

(test edge-clipped-selection-and-search-reveal
  (let* ((m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m))
         (prefix (make-string 120 :initial-element #\.))
         (needle "TARGET_TOKEN_SPAN")
         (suffix (make-string 120 :initial-element #\.))
         (text (format nil "~A~A~A~%~{~*filler~%~}end"
                       prefix needle suffix
                       (loop repeat 30 collect "x"))))
    (setf (editor-morph-wrap-mode m) :trim)
    (%trace-scroll-step "editor-handle-resize"
      (editor-handle-resize m 260 140))
    (%trace-scroll-step "buffer-set-text"
      (buffer-set-text buf text))

    ;; Selection spanning across horizontal viewport edges still snapshots cleanly.
    (setf (buffer-selection-anchor buf) 10
          (buffer-cursor-pos buf) (+ 120 (length needle) 30))
    (editor-handle-scroll m 25 0)
    (%trace-scroll-step "capture-snapshot"
      (multiple-value-bind (w h)
          (mc:capture-snapshot
           (lambda (_surface _w _h)
             (declare (ignore _surface _w _h))
             (render-editor-content m))
           :width 260
           :height 140)
        (is (= 260 w))
        (is (= 140 h))))

    (%trace-scroll-step "find-mode-typing"
      (setf (buffer-cursor-pos buf) (buffer-length buf))
      (editor-handle-key m "" "f" 0 '(:alt))
      (loop for ch across needle
            for s = (string ch)
            do (editor-handle-key m s s 0 '())))
    (%trace-scroll-step "find-mode-return"
      (editor-handle-key m "" "Return" 0 '()))
    (is (string= needle (buffer-selected-text buf)))
    (is (= 0 (editor-morph-first-line m)))
    (multiple-value-bind (vis-lines vis-cols _max-fl _max-fc)
        (basic-editor-morph::%editor-visible-bounds m)
      (declare (ignore _max-fl _max-fc))
      (let* ((layout (basic-editor-morph::editor-layout-now m))
             (match-start (- (buffer-cursor-pos buf) (length needle))))
        (multiple-value-bind (start-row start-col) (pos-to-row-col layout match-start)
          (is (<= (editor-morph-first-line m) start-row))
          (is (< start-row (+ (editor-morph-first-line m) vis-lines)))
          (when (< (length needle) vis-cols)
            (is (<= (editor-morph-first-col m) start-col))))))))

(test editor-composite-scrollbar-visibility-and-sync
  (let* ((world (make-instance 'bm:world-morph))
         (m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m))
         (vbar (bm:v-scroll-bar m))
         (hbar (bm:h-scroll-bar m))
         (long-text (format nil "~{~A~^~%~}"
                            (loop for i from 1 to 40
                                  collect (format nil "line-~2,'0D-~A"
                                                  i (make-string 120 :initial-element #\x))))))
    (bm:add-morph world m)
    (editor-handle-resize m 320 140)
    (buffer-set-text buf long-text)
    (basic-editor-morph::%invalidate-editor-layout m)
    (basic-editor-morph::%clamp-scroll-offsets m)
    (bm:layout-submorphs m)

    ;; :wrap mode hides the horizontal bar and shows the vertical bar.
    (is-true (typep vbar 'bm:scrollbar-morph))
    (is-true (typep hbar 'bm:scrollbar-morph))
    (is (> (bm:x (bm:extent vbar)) 0))
    (is (= 0 (bm:y (bm:extent hbar))))

    ;; :trim mode enables both bars.
    (editor-toggle-wrap m)
    (bm:layout-submorphs m)
    (is (eq :trim (editor-morph-wrap-mode m)))
    (is (> (bm:x (bm:extent vbar)) 0))
    (is (> (bm:y (bm:extent hbar)) 0))

    ;; Wheel scroll updates scrollbar values without re-entering callbacks.
    (editor-handle-scroll m 5 4)
    (is (= (editor-morph-first-line m) (round (bm:scroll-value vbar))))
    (is (= (editor-morph-first-col m) (round (bm:scroll-value hbar))))

    ;; Programmatic scrollbar change updates the editor offset.
    (bm:set-scrollbar-value vbar 10 :notify-p t)
    (is (= 10 (editor-morph-first-line m)))
    (bm:set-scrollbar-value hbar 12 :notify-p t)
    (is (= 12 (editor-morph-first-col m)))

    ;; Clicking a scrollbar keeps keyboard focus on the editor morph.
    (setf (bm:world-keyboard-focus world) m)
    (multiple-value-bind (vx vy) (bm:morph-global-offset vbar)
      (editor-handle-mouse-button m :pressed 1 (+ vx 2) (+ vy 2))
      (is (eq m (bm:world-keyboard-focus world)))
      (editor-handle-mouse-button m :released 1 (+ vx 2) (+ vy 2)))))

;;; ======================= fixture-driven scrolling ===========================
(defun %example-text-path (filename)
  "Resolve FILENAME under the editor_example_texts static module of
:basic-editor-morph/tests. Signals a clear error if the system or static
file component cannot be found."
  (let* ((system (asdf:find-system :basic-editor-morph/tests nil))
         (component (and system
                         (asdf:find-component system
                                              (list "editor_example_texts" filename)))))
    (unless system
      (error "Cannot find ASDF system :basic-editor-morph/tests"))
    (unless component
      (error "Cannot find static-file component ~S in editor_example_texts of :basic-editor-morph/tests"
             filename))
    (asdf:component-pathname component)))

(defun %example-text-content (filename)
  "Read FILENAME from editor_example_texts as UTF-8 and return its string contents."
  (uiop:read-file-string (%example-text-path filename) :external-format :utf-8))

(test few-pages-fixture-content-and-scrolling
  "Load few-pages-with-long-lines.txt and verify: multibyte UTF-8 round-trips,
the fixture spans multiple pages in both :wrap and :trim modes, the long line
gives a large max-col in :trim, scroll offsets clamp, and the trailing-row
rule matches whether the file ends with a newline."
  (let* ((text (%example-text-content "few-pages-with-long-lines.txt"))
         (m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m)))
    ;; Gross sanity: the fixture is a real, non-trivial text.
    (is (> (length text) 1000))

    ;; Multibyte UTF-8 round-trip: Latin-1 (French), Polish, Cyrillic, Greek, Hebrew.
    (dolist (needle (list "crème brûlée"
                          "Mężczyźni"
                          "Мужчины"
                          "ἀγάπη"
                          "אָדָ֥ם"))
      (is (search needle text)
          "fixture should contain ~S" needle))

    ;; Put the text in the editor and give it a small viewport.
    (editor-handle-resize m 320 140)
    (buffer-set-text buf text)
    (basic-editor-morph::%invalidate-editor-layout m)

    ;; The buffer holds exactly the text read from disk (no loss, no mangling).
    (is (string= text (buffer-string buf)))

    (dolist (mode '(:wrap :trim))
      (setf (editor-morph-wrap-mode m) mode)
      (basic-editor-morph::%invalidate-editor-layout m)
      (multiple-value-bind (vis-lines vis-cols max-fl max-fc)
          (basic-editor-morph::%editor-visible-bounds m)
        (declare (ignore vis-cols))
        (let ((layout (basic-editor-morph::editor-layout-now m)))
          ;; B1: "few pages" — more than two screenfuls of visual rows.
          (is (> (editor-layout-row-count layout) (* 2 vis-lines))
              "expected more than 2 pages of visual rows in ~S mode" mode)
          ;; B4: the long Lorem line is much longer than a viewport in :trim.
          (when (eq mode :trim)
            (is (> (editor-layout-max-col layout) 200)
                "expected a very long line in :trim mode")))
        ;; Scroll clamping: wheel down past EOF clamps to max-first-line.
        (editor-handle-scroll m 0 10000)
        (is (= max-fl (editor-morph-first-line m)))
        ;; Scroll back to top.
        (editor-handle-scroll m 0 -10000)
        (is (= 0 (editor-morph-first-line m)))
        ;; Horizontal scroll: :trim scrolls and clamps; :wrap stays at col 0.
        (editor-handle-scroll m 10000 0)
        (if (eq mode :trim)
            (is (= max-fc (editor-morph-first-col m)))
            (is (= 0 (editor-morph-first-col m))))
        (editor-handle-scroll m -10000 0)
        (is (= 0 (editor-morph-first-col m)))))

    ;; C3: trailing-row rule. If the file ends with a newline, the last visual
    ;; row is the empty trailing row [len, len); otherwise the last row's end is
    ;; len and its home is < len.
    (let* ((layout (basic-editor-morph::editor-layout-now m))
           (last-row (layout-row-at-index layout
                                          (1- (editor-layout-row-count layout))))
           (len (length text)))
      (if (char= #\Newline (char text (1- len)))
          (progn
            (is (= len (visual-row-home last-row)))
            (is (= len (visual-row-end last-row))))
          (progn
            (is (< (visual-row-home last-row) len))
            (is (= len (visual-row-end last-row))))))))
