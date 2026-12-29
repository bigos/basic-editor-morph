(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(test wrap-layout-and-search-wraparound
      (let* ((layout (compute-editor-layout (format nil "alpha~%abcdefghij~%alpha")
                                            :wrap-mode :wrap
                                            :wrap-column 5))
             (buf (make-editor-buffer :text "foo bar foo baz foo"))
             (st (make-editor-search-state)))
        (is (= 4 (editor-layout-row-count layout)))
        (search-begin st 0)
        (search-append st "foo")
        (is (= 0 (search-next st buf)))
        (is (= 8 (search-next st buf)))
        (is (= 16 (search-next st buf)))
        (is (= 0 (search-next st buf)))
        (is (= 16 (search-prev st buf)))))

(test search-overlap-and-prev-boundary
      ;; Overlapping matches: search-next advances by 1, so "aaa"/"aa" matches at 0 then 1.
      (let ((buf (make-editor-buffer :text "aaa"))
            (st (make-editor-search-state)))
        (search-begin st 0)
        (search-append st "aa")
        (is (= 0 (search-next st buf)))
        (is (= 1 (search-next st buf)))
        ;; Third call wraps back to 0.
        (is (= 0 (search-next st buf))))

      ;; search-prev from position 0 wraps to the last match.
      (let ((buf (make-editor-buffer :text "foo bar foo baz foo"))
            (st (make-editor-search-state)))
        (search-begin st 0)
        (search-append st "foo")
        (is (= 16 (search-prev st buf)))
        ;; From the last match, prev goes to the previous one.
        (is (= 8 (search-prev st buf)))
        (is (= 0 (search-prev st buf)))
        ;; From the first match, prev wraps to the last.
        (is (= 16 (search-prev st buf)))))

(test wrapped-row-boundary-conventions
  "Pin the wrap-boundary convention: End stays on the current visual row (last
character, or the newline slot for a newline-terminated row), Home returns to
that row's home, and Right from the last character of a wrapped row advances
to the next row's column 0."
  (let* ((text (format nil "abcdefghij~%xyz"))
         (layout (compute-editor-layout text :wrap-mode :wrap :wrap-column 5))
         (m (make-instance 'basic-editor-morph))
         (buf (editor-morph-buffer m)))
    ;; Layout sanity: "abcdefghij" at wrap 5 => rows [0,5) and [5,11) (the
    ;; second includes the newline at index 10), then "xyz" => row [11,14).
    (is (= 3 (editor-layout-row-count layout)))
    (is (= 0 (visual-row-home (layout-row-at-index layout 0))))
    (is (= 5 (visual-row-end (layout-row-at-index layout 0))))
    (is (not (visual-row-ends-with-newline-p (layout-row-at-index layout 0))))
    (is (= 5 (visual-row-home (layout-row-at-index layout 1))))
    (is (= 11 (visual-row-end (layout-row-at-index layout 1))))
    (is (visual-row-ends-with-newline-p (layout-row-at-index layout 1)))
    (is (= 11 (visual-row-home (layout-row-at-index layout 2))))
    (is (= 14 (visual-row-end (layout-row-at-index layout 2))))
    (is (not (visual-row-ends-with-newline-p (layout-row-at-index layout 2))))

    ;; Put the same text in the buffer and configure the morph's wrap settings
    ;; so editor-move-* / editor-layout-now agree with LAYOUT.
    (buffer-set-text buf text)
    (setf (editor-morph-wrap-mode m) :wrap
          (editor-morph-wrap-column m) 5)
    (basic-editor-morph::%invalidate-editor-layout m)

    ;; End on row 0 (cursor at position 2, i.e. row 0 col 2) lands on the last
    ;; character of row 0, not on row 1's column 0.
    (editor-move-cursor-pos m 2)
    (editor-move-end m)
    (is (= 4 (buffer-cursor-pos buf)))
    (multiple-value-bind (r c) (pos-to-row-col layout (buffer-cursor-pos buf))
      (is (= 0 r))
      (is (= 4 c)))

    ;; Home after that End moves to row 0's home (position 0) — not a no-op.
    (editor-move-home m)
    (is (= 0 (buffer-cursor-pos buf)))
    (multiple-value-bind (r c) (pos-to-row-col layout (buffer-cursor-pos buf))
      (is (= 0 r))
      (is (= 0 c)))

    ;; Right from the last character of a wrapped row (position 4) advances to
    ;; the boundary, which pos-to-row-col attributes to row 1 column 0.
    (editor-move-cursor-pos m 4)
    (editor-move-right m)
    (is (= 5 (buffer-cursor-pos buf)))
    (multiple-value-bind (r c) (pos-to-row-col layout (buffer-cursor-pos buf))
      (is (= 1 r))
      (is (= 0 c)))

    ;; End on row 1 (the last visual row of the newline-terminated logical line)
    ;; lands on the newline slot, position 10, which pos-to-row-col reports as
    ;; (row 1, col 5).
    (editor-move-cursor-pos m 7)
    (editor-move-end m)
    (is (= 10 (buffer-cursor-pos buf)))
    (multiple-value-bind (r c) (pos-to-row-col layout (buffer-cursor-pos buf))
      (is (= 1 r))
      (is (= 5 c)))

    ;; End on the final row (row 2, "xyz", no trailing newline) lands at EOF.
    (editor-move-cursor-pos m 12)
    (editor-move-end m)
    (is (= 14 (buffer-cursor-pos buf)))
    (multiple-value-bind (r c) (pos-to-row-col layout (buffer-cursor-pos buf))
      (is (= 2 r))
      (is (= 3 c)))))
