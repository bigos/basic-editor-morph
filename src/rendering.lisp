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

(defun %draw-line-number (label gutter-w y-top baseline-offset)
  "Draw LABEL right-aligned in the gutter (width GUTTER-W) at vertical offset Y-TOP."
  (when (mc:active-cairo-context)
    (let* ((text-w (multiple-value-bind (_xb _yb width _h _xa _ya)
                       (cairo:text-extents label)
                     (declare (ignore _xb _yb _h _xa _ya))
                     (or width 0)))
           (tx (max 2 (- gutter-w text-w 4))))
      (mc:set-rgba "gray")
      (cairo:move-to tx (+ y-top baseline-offset))
      (cairo:show-text label))))

(defun render-editor-content (morph)
  (multiple-value-bind (w h status-h gutter-w pad-x pad-y body-h inner-w inner-h char-w line-h)
      (%editor-viewport-metrics morph)
    (declare (ignore body-h))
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
           (baseline-offset (%font-baseline-y font-size))
           (v-sb-w (%editor-scrollbar-thickness morph :vertical))
           (h-sb-h (%editor-scrollbar-thickness morph :horizontal))
           (pane-w (max 0 (- w v-sb-w)))
           (pane-h (max 0 (- h status-h h-sb-h))))
      ;; Background
      (mc:set-rgba (or (bm:color morph) "white"))
      (cairo:rectangle 0 0 pane-w pane-h)
      (cairo:fill-path)

      (when (mc:active-cairo-context)
        (cairo:select-font-face "Ubuntu Mono" :normal :normal)
        (cairo:set-font-size font-size))

      ;; Gutter background (drawn before the body clip so it is not clipped out)
      (mc:set-rgba "light gray")
      (cairo:rectangle 0 0 gutter-w pane-h)
      (cairo:fill-path)

      ;; Clip to viewport body
      (mc:with-clip-rect (0 0 pane-w pane-h)
        (loop for r-idx from first-line below last-line
              for row = (layout-row-at-index layout r-idx)
              for y-top = (+ pad-y (* (- r-idx first-line) line-h))
              for row-home = (visual-row-home row)
              for row-end = (+ row-home (visual-row-content-length row))
              for row-str = (subseq str
                                    (min row-home (length str))
                                    (min row-end (length str)))
              do
                 ;; Logical line number, only on the first visual row of each
                 ;; logical line.
                 (when (visual-row-logical-line-first-p row)
                   (%draw-line-number (format nil "~D" (visual-row-logical-line row))
                                      gutter-w y-top baseline-offset))
                 ;; Selection highlight
                 (multiple-value-bind (rel-s rel-e) (%selection-range-on-row buf row-home row-end)
                   (when rel-s
                     (let* ((vis-start (max rel-s first-col))
                            (vis-end (min rel-e (+ first-col vis-cols))))
                       (when (< vis-start vis-end)
                         (let ((sx (+ gutter-w pad-x (* (- vis-start first-col) char-w)))
                               (sw (* (- vis-end vis-start) char-w)))
                           (mc:set-rgba "light blue")
                           (cairo:rectangle sx y-top sw line-h)
                           (cairo:fill-path))))))
                 ;; Text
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
        (cairo:rectangle 1 1 (max 0 (- pane-w 2)) (max 0 (- pane-h 2)))
        (cairo:stroke))

      ;; Corner square where V and H scrollbars meet
      (when (and (plusp v-sb-w) (plusp h-sb-h))
        (mc:set-rgba "gainsboro")
        (cairo:rectangle pane-w pane-h v-sb-w h-sb-h)
        (cairo:fill-path))

      ;; Optional status strip (sits below the H scrollbar)
      (when (editor-morph-show-status-p morph)
        (let ((status-y (+ pane-h h-sb-h)))
          (mc:set-rgba "gainsboro")
          (cairo:rectangle 0 status-y w status-h)
          (cairo:fill-path)
          (mc:set-rgba "black")
          (cairo:move-to 6 (+ status-y 16))
          (cairo:show-text (editor-morph-status-text morph))))

      ;; Outer border
      (mc:set-rgba (or (bm:border-color morph) "gray"))
      (cairo:set-line-width 1.0)
      (cairo:rectangle 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)))
      (cairo:stroke))))

(defmethod bm:layout-submorphs ((morph basic-editor-morph))
  (let* ((ext (bm:ensure-extent morph))
         (w (max 0 (or (bm:x ext) 0)))
         (h (max 0 (or (bm:y ext) 0)))
         (status-h (if (editor-morph-show-status-p morph) 24 0))
         (pane-area-h (max 0 (- h status-h)))
         (vbar (and (slot-boundp morph 'bm:v-scroll-bar) (bm:v-scroll-bar morph)))
         (hbar (and (slot-boundp morph 'bm:h-scroll-bar) (bm:h-scroll-bar morph)))
         (v-thick (%editor-scrollbar-thickness morph :vertical))
         (h-thick (%editor-scrollbar-thickness morph :horizontal))
         (show-v (and vbar (plusp v-thick)))
         (show-h (and hbar (plusp h-thick)))
         (vw (max 0 (- w (if show-v v-thick 0))))
         (vh (max 0 (- pane-area-h (if show-h h-thick 0)))))
    (when vbar
      (let ((vext (bm:ensure-extent vbar)))
        (if show-v
            (progn
              (setf (bm:x vext) v-thick
                    (bm:y vext) vh
                    (bm:viewport-extent vbar) vh)
              (bm:set-location-xy vbar vw 0))
            (progn
              (setf (bm:x vext) 0
                    (bm:y vext) 0
                    (bm:dragging-p vbar) nil
                    (bm:drag-offset vbar) 0)))))
    (when hbar
      (let ((hext (bm:ensure-extent hbar)))
        (if show-h
            (progn
              (setf (bm:x hext) vw
                    (bm:y hext) h-thick
                    (bm:viewport-extent hbar) vw)
              (bm:set-location-xy hbar 0 vh))
            (progn
              (setf (bm:x hext) 0
                    (bm:y hext) 0
                    (bm:dragging-p hbar) nil
                    (bm:drag-offset hbar) 0)))))))

(defmethod bm:render ((morph basic-editor-morph))
  (%sync-scrollbars-from-editor morph)
  (bm:layout-submorphs morph)
  (render-editor-content morph))

(defun editor-snapshot-png (morph png-path &key (width 600) (height 320))
  (let ((ext (bm:ensure-extent morph)))
    (setf (bm:x ext) width
          (bm:y ext) height))
  (%invalidate-editor-layout morph)
  (%sync-scrollbars-from-editor morph)
  (bm:layout-submorphs morph)
  (mc:capture-snapshot
   (lambda (_surface _w _h)
     (declare (ignore _surface _w _h))
     (bm:render-morph morph))
   :width width
   :height height
   :png-path png-path))
