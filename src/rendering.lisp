(in-package #:basic-editor-morph)

(defun %font-baseline-y (size)
  (max 1 (round (* size 0.8))))

(defun %selection-range-on-row (buf row-home row-end)
  (multiple-value-bind (sel-s sel-e) (buffer-selection-range buf)
    (when sel-s
      (let ((start (max sel-s row-home))
            (end (min sel-e row-end)))
        (when (< start end)
          (values (- start row-home) (- end row-home)))))))

(defun %morph-has-focus-p (morph)
  (bm:morph-has-focus-p morph))

(defun render-editor-content (morph)
  (multiple-value-bind (w h status-h gutter-w pad-x pad-y body-h inner-w inner-h char-w line-h)
      (%editor-viewport-metrics morph)
    (let* ((buf (editor-morph-buffer morph))
           (str (buffer-string buf))
           (layout (editor-layout-now morph))
           (first-line (editor-morph-first-line morph))
           (first-col (editor-morph-first-col morph))
           (vis-lines (max 1 (ceiling inner-h (max 1 line-h))))
           (vis-cols (max 1 (ceiling inner-w (max 1 char-w))))
           (last-line (min (editor-layout-row-count layout) (+ first-line vis-lines)))
           (focused-p (%morph-has-focus-p morph))
           (font-size (editor-morph-font-size morph))
           (baseline-offset (%font-baseline-y font-size)))
      ;; Background & border
      (mc:set-rgba (or (bm:color morph) "white"))
      (cairo:rectangle 0 0 w h)
      (cairo:fill-path)

      ;; Clip to viewport body
      (mc:with-clip-rect (gutter-w 0 (max 0 (- w gutter-w)) body-h)
        (when (mc:active-cairo-context)
          (cairo:select-font-face "Ubuntu Mono" :normal :normal)
          (cairo:set-font-size font-size))
        (loop for r-idx from first-line below last-line
              for row = (layout-row-at-index layout r-idx)
              for y-top = (+ pad-y (* (- r-idx first-line) line-h))
              for row-home = (visual-row-home row)
              for row-end = (+ row-home (visual-row-content-length row))
              for row-str = (subseq str
                                    (min row-home (length str))
                                    (min row-end (length str)))
              do (multiple-value-bind (rel-s rel-e) (%selection-range-on-row buf row-home row-end)
                   (when rel-s
                     (let* ((vis-start (max rel-s first-col))
                            (vis-end (min rel-e (+ first-col vis-cols))))
                       (when (< vis-start vis-end)
                         (let ((sx (+ gutter-w pad-x (* (- vis-start first-col) char-w)))
                               (sw (* (- vis-end vis-start) char-w)))
                           (mc:set-rgba "light blue")
                           (cairo:rectangle sx y-top sw line-h)
                           (cairo:fill-path))))))
                 (let* ((start-col (min first-col (length row-str)))
                        (end-col (min (length row-str) (+ first-col vis-cols)))
                        (visible-str (subseq row-str start-col end-col)))
                   (mc:set-rgba "black")
                   (cairo:move-to (+ gutter-w pad-x) (+ y-top baseline-offset))
                   (cairo:show-text visible-str))))

      ;; Caret
      (multiple-value-bind (cur-row cur-col) (pos-to-row-col layout (buffer-cursor-pos buf))
        (when (and (<= first-line cur-row) (< cur-row last-line))
          (let ((cx (+ gutter-w pad-x (* (max 0 (- cur-col first-col)) char-w)))
                (cy (+ pad-y (* (- cur-row first-line) line-h))))
            (mc:set-rgba "red")
            (cairo:set-line-width (if focused-p 2.0 1.0))
            (cairo:move-to cx cy)
            (cairo:line-to cx (+ cy line-h))
            (cairo:stroke))))

      ;; Focus ring
      (when focused-p
        (mc:set-rgba "blue")
        (cairo:set-line-width 1.5)
        (cairo:rectangle 1 1 (max 0 (- w 2)) (max 0 (- body-h 2)))
        (cairo:stroke))

      ;; Optional status strip
      (when (editor-morph-show-status-p morph)
        (mc:set-rgba "gainsboro")
        (cairo:rectangle 0 body-h w status-h)
        (cairo:fill-path)
        (mc:set-rgba "black")
        (cairo:move-to 6 (+ body-h 16))
        (cairo:show-text (editor-morph-status-text morph)))

      ;; Outer border
      (mc:set-rgba (or (bm:border-color morph) "gray"))
      (cairo:set-line-width 1.0)
      (cairo:rectangle 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)))
      (cairo:stroke))))

(defmethod bm:render ((morph basic-editor-morph))
  (render-editor-content morph))

(defun editor-snapshot-png (morph png-path &key (width 600) (height 320))
  (let ((ext (bm:ensure-extent morph)))
    (setf (bm:x ext) width
          (bm:y ext) height))
  (%invalidate-editor-layout morph)
  (mc:capture-snapshot
   (lambda (_surface _w _h)
     (declare (ignore _surface _w _h))
     (render-editor-content morph))
   :width width
   :height height
   :png-path png-path))
