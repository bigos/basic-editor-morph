(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

;;; ============= widget rendering =============================================
(defmethod render ((morph placed-morph))
  (draw-morph-box morph))

(defmethod render-morph ((morph placed-morph) &optional (ox 0) (oy 0))
  (when (morph-visible-p morph ox oy)
    (multiple-value-bind (nx ny) (morph-child-offset morph ox oy)
      (let ((lx (- nx ox))
            (ly (- ny oy)))
        (cairo:save)
        (cairo:translate lx ly)
        (unwind-protect
             (progn
               (render morph)
               (dolist (sub (submorphs morph))
                 (render-morph sub nx ny)))
          (cairo:restore))))))

(defmethod render ((morph scrollbar-morph))
  (let* ((ext (extent morph))
         (w (if (and ext (x ext)) (x ext) 0))
         (h (if (and ext (y ext)) (y ext) 0)))
    (when (and (> w 0) (> h 0))
      (draw-box-rect 0 0 w h (or (track-color morph) "gainsboro"))
      (multiple-value-bind (thumb-pos thumb-size track-len max-scroll)
          (scrollbar-thumb-metrics morph)
        (declare (ignore track-len))
        (when (and (plusp max-scroll) (> thumb-size 0))
          (let ((fill (cond
                        ((dragging-p morph) (or (thumb-drag-color morph) "dim gray"))
                        ((thumb-hovered-p morph) (or (thumb-hover-color morph) "dark gray"))
                        (t (or (thumb-color morph) "silver")))))
            (if (eq (orientation morph) :horizontal)
                (draw-box-rect thumb-pos 1 thumb-size (max 0 (- h 2)) fill)
                (draw-box-rect 1 thumb-pos (max 0 (- w 2)) thumb-size fill)))))
      (set-rgba (or (and (slot-boundp morph 'border-color) (border-color morph))
                    "gray"))
      (cairo:set-line-width 1.0)
      (cairo:rectangle 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)))
      (cairo:stroke))))

(defmethod render ((morph label-morph))
  (when (and (slot-boundp morph 'color) (color morph))
    (call-next-method))
  (draw-morph-label morph (render-text-for-color morph)))

(defmethod widget-text ((morph text-model-morph))
  (if (text-getter morph)
      (funcall (text-getter morph) (model morph))
      (or (text morph) "")))

(defmethod (setf widget-text) (value (morph text-model-morph))
  (let ((str (or value "")))
    (if (text-setter morph)
        (funcall (text-setter morph) str (model morph))
        (setf (text morph) str))
    str))

(defmethod (setf widget-text) :after (value (morph text-model-morph))
  (declare (ignore value))
  (invalidate-text-metrics morph))

(defmethod render ((morph text-model-morph))
  (call-next-method)
  (let* ((ext (extent morph))
         (w (x ext))
         (h (y ext))
         (pad 4)
         (txt (format nil "~A" (widget-text morph))))
    (clamp-cursor morph)
    (cairo:save)
    (cairo:rectangle pad 0 (max 0 (- w (* 2 pad))) h)
    (cairo:clip)
    (render-prepare-to-show-text morph)
    (let* ((prefix (subseq txt 0 (cursor-pos morph)))
           (cursor-x (safe-text-advance-width morph prefix))
           (total-w (safe-text-advance-width morph txt))
           (inner-w (max 0 (- w (* 2 pad))))
           (max-scroll (max 0 (- total-w inner-w))))
      (when (> (- cursor-x (scroll-x morph)) inner-w)
        (setf (scroll-x morph) (- cursor-x inner-w)))
      (when (< (- cursor-x (scroll-x morph)) 0)
        (setf (scroll-x morph) cursor-x))
      (setf (scroll-x morph)
            (max 0 (min (scroll-x morph) max-scroll)))
      (let ((draw-x (- pad (scroll-x morph)))
            (baseline-y (font-baseline-y (nth-value 1 (resolve-font-spec morph)))))
        (multiple-value-bind (sel-s sel-e) (selection-bounds morph)
          (when sel-s
            (let* ((x1 (+ draw-x (safe-text-advance-width morph (subseq txt 0 sel-s))))
                   (x2 (+ draw-x (safe-text-advance-width morph (subseq txt 0 sel-e)))))
              (set-rgba "light blue")
              (cairo:rectangle x1 3 (- x2 x1) (- h 6))
              (cairo:fill-path))))
        (set-rgba "red")
        (cairo:move-to draw-x baseline-y)
        (cairo:show-text txt)
        (when (morph-has-focus-p morph)
          (let ((caret-x (+ draw-x cursor-x)))
            (set-rgba "black")
            (cairo:set-line-width 1.5)
            (cairo:move-to caret-x 3)
            (cairo:line-to caret-x (- h 3))
            (cairo:stroke)))))
    (cairo:restore))
  (when (morph-has-focus-p morph)
    (let ((ext (extent morph)))
      (set-rgba "blue")
      (cairo:set-line-width 2.0)
      (cairo:rectangle 1 1 (- (x ext) 2) (- (y ext) 2))
      (cairo:stroke))))

(defmethod render ((morph pluggable-list-morph))
  (call-next-method)
  (let* ((ext (extent morph))
         (w (if (and ext (x ext)) (x ext) 0))
         (h (if (and ext (y ext)) (y ext) 0))
         (sb-w 14)
         (inner-w (max 0 (- w sb-w)))
         (ih (max 1 (item-height morph)))
         (all (list-items morph))
         (count (length all))
         (sel (list-selected-index morph))
         (max-scroll (max 0 (- (* count ih) h))))
    (setf (scroll-y morph) (max 0 (min (scroll-y morph) max-scroll)))
    (cairo:save)
    (cairo:rectangle 0 0 inner-w h)
    (cairo:clip)
    (render-prepare-to-show-text morph)
    (multiple-value-bind (family size slant weight default-color)
        (resolve-font-spec morph)
      (declare (ignore family slant weight))
      (loop for item in all
            for idx from 1
            for y0 = (- (* (1- idx) ih) (scroll-y morph))
            when (and (< y0 h) (> (+ y0 ih) 0))
              do (when (= idx sel)
                   (draw-box-rect 0 y0 inner-w ih (selection-color morph)))
                 (set-rgba default-color)
                 (cairo:move-to 6 (+ y0 (font-baseline-y size)))
                 (cairo:show-text (format nil "~A" item))))
    (cairo:restore)
    ;; Vertical scrollbar track & thumb
    (when (> w sb-w)
      (let ((sx (- w sb-w)))
        (draw-box-rect sx 0 sb-w h "gainsboro")
        (let* ((total-h (max h (* count ih)))
               (thumb-h (max 18 (round (* h (/ (float h) total-h)))))
               (track-range (max 0 (- h thumb-h)))
               (thumb-y (if (plusp max-scroll)
                            (round (* track-range (/ (float (scroll-y morph)) max-scroll)))
                            0)))
          (draw-box-rect (+ sx 1) thumb-y (- sb-w 2) thumb-h "silver"))
        (set-rgba "gray")
        (cairo:set-line-width 1.0)
        (cairo:rectangle (+ sx 0.5) 0.5 (1- sb-w) (max 0 (1- h)))
        (cairo:stroke)))
    ;; Outer border
    (set-rgba (or (and (slot-boundp morph 'border-color) (border-color morph))
                            "gray"))
    (cairo:set-line-width 1.0)
    (cairo:rectangle 0.5 0.5 (max 0 (1- w)) (max 0 (1- h)))
    (cairo:stroke)))

;;; ------------ world & tooltips ----------------------------------------------
(defmethod initialize-instance :after ((morph world-morph) &key)
  (setf (id morph) 1
        (owner morph) nil
        (pressed-morph morph) nil
        (damage-recorder morph) nil
        (location morph) (build-location 0 0)
        (extent morph) (make-instance 'extent
                                      :x (or (car *window-size*) 600)
                                      :y (or (cdr *window-size*) 400)))
  (unless (active-hand morph)
    (setf (active-hand morph)
          (make-instance 'hand-morph
                         :mouse-over-handler (make-instance 'mouse-over-handler)))))

(defun active-tooltip-morph (world)
  (let* ((hand (and world (active-hand world)))
         (handler (and hand (mouse-over-handler hand))))
    (when handler
      (find-if (lambda (m)
                 (and (typep m 'placed-morph)
                      (tooltip m)
                      (plusp (length (tooltip m)))))
               (reverse (mouse-over-morphs handler))))))

(defun tooltip-box-rect (world target pos)
  "Return (VALUES bx by box-w box-h) for TARGET's tooltip anchored at POS."
  (let ((world-ext (extent world)))
    (assert (and world-ext (realp (x world-ext)) (realp (y world-ext)))
            (world)
            "tooltip-box-rect requires WORLD with numeric extent, got ~S." world)
    (let* ((text (tooltip target))
           (pad-x 6)
           (text-w (ceiling (safe-text-advance-width target text)))
           (box-w (+ text-w (* 2 pad-x)))
           (box-h 22)
           (max-x (max 0 (- (x world-ext) box-w)))
           (max-y (max 0 (- (y world-ext) box-h))))
      (values (min max-x (max 0 (+ (car pos) 12)))
              (min max-y (max 0 (+ (cdr pos) 16)))
              box-w
              box-h))))

(defun record-tooltip-damage (world)
  "Record the current tooltip's bounding box (including 1px stroke) on WORLD."
  (let* ((hand (and world (active-hand world)))
         (target (and hand (tooltip-morph hand)))
         (pos (and hand (tooltip-position hand))))
    (when (and target pos (tooltip target) (plusp (length (tooltip target))))
      (multiple-value-bind (bx by bw bh) (tooltip-box-rect world target pos)
        (record-damage-rect world (1- bx) (1- by) (+ bw 2) (+ bh 2))))))

(defun render-tooltip-overlay (world)
  (let* ((hand (and world (active-hand world)))
         (target (and hand (tooltip-morph hand)))
         (pos (and hand (tooltip-position hand))))
    (when (and target pos (tooltip target) (plusp (length (tooltip target))))
      (multiple-value-bind (bx by box-w box-h) (tooltip-box-rect world target pos)
        (let ((pad-x 6)
              (pad-y 4))
          (cairo:save)
          (draw-box-rect bx by box-w box-h "light yellow")
          (set-rgba "black")
          (cairo:set-line-width 1.0)
          (cairo:rectangle bx by box-w box-h)
          (cairo:stroke)
          (cairo:move-to (+ bx pad-x) (+ by pad-y 12))
          (cairo:show-text (tooltip target))
          (cairo:restore))))))

(defun update-tooltip-anchor (world x y)
  "Anchor tooltip at (X, Y) when entering a tooltip-bearing morph, or clear it on exit.
  Record damage for old/new tooltip rects and return T if the visible tooltip target changed."
  (let* ((hand (and world (active-hand world)))
         (target (active-tooltip-morph world))
         (prev-target (and hand (tooltip-morph hand))))
    (when hand
      (setf (hover-position hand) (cons x y))
      (cond
        ((null target)
         (when prev-target
           (record-tooltip-damage world)
           (setf (tooltip-morph hand) nil
                 (tooltip-position hand) nil)))
        ((not (eq target prev-target))
         (when prev-target
           (record-tooltip-damage world))
         (setf (tooltip-morph hand) target
               (tooltip-position hand) (cons x y))
         (record-tooltip-damage world))))
    (not (eq target prev-target))))

(defun clear-tooltip-anchor (world)
  "Clear any active tooltip on WORLD and record damage for its old bounding box."
  (let ((hand (and world (active-hand world))))
    (when (and hand (tooltip-morph hand))
      (record-tooltip-damage world)
      (setf (tooltip-morph hand) nil
            (tooltip-position hand) nil)
      t)))

(defmethod render-world ((morph world-morph))
  (let ((ext (extent morph))
        (rects (damage-recorder morph))
        (bg-color (or (and (slot-boundp morph 'color) (color morph))
                      "grey")))
    (when ext
      (if (and rects (active-cairo-context))
          (progn
            (cairo:save)
            (unwind-protect
                 (progn
                   ;; Clip drawing to recorded dirty rectangles before rendering the world and submorphs.
                   (apply-damage-clip rects)
                   (draw-box-rect 0 0 (x ext) (y ext) bg-color)
                   (dolist (m (submorphs morph))
                     (render-morph m 0 0)))
              (cairo:restore))
            (render-tooltip-overlay morph))
          (progn
            (draw-box-rect 0 0 (x ext) (y ext) bg-color)
            (dolist (m (submorphs morph))
              (render-morph m 0 0))
            (render-tooltip-overlay morph)))))
  (clear-needs-redraw morph))

(defmethod resize ((morph world-morph) w h)
  "Resize the world on window resize"
  (let ((world-ext (ensure-extent morph)))
    (setf (x world-ext) w
          (y world-ext) h))
  (dolist (sub (submorphs morph))
    (let ((spec (layout-spec sub)))
      (when spec
        (let ((ext (ensure-extent sub)))
          (when (proportional-width spec)
            (setf (x ext) (round (* w (proportional-width spec)))))
          (when (proportional-height spec)
            (setf (y ext) (round (* h (proportional-height spec))))))))
    (layout-submorphs sub))
  (record-damage-rect morph 0 0 w h))

(defmethod initialize-instance :after ((morph checkbox-morph) &key)
  (unless (and (slot-boundp morph 'color) (color morph))
    (setf (color morph) "white"))
  (unless (and (slot-boundp morph 'mouse-over-color) (mouse-over-color morph))
    (setf (mouse-over-color morph) "light yellow"))
  (unless (extent morph)
    (let* ((lbl (or (label morph) ""))
           (text-w (if (plusp (length lbl))
                       (+ 8 (ceiling (safe-text-advance-width morph lbl)))
                       0)))
      (setf (extent morph)
            (make-instance 'extent
                           :x (+ (box-size morph) text-w 4)
                           :y (max 22 (+ (box-size morph) 4)))))))

(defmethod render ((morph checkbox-morph))
  (let* ((ext (extent morph))
         (h (if ext (y ext) 22))
         (bs (box-size morph))
         (bx 2)
         (by (max 0 (round (- h bs) 2)))
         (checked-p (and (state-selector morph)
                         (funcall (state-selector morph))))
         (fill (cond
                 ((is-pressed morph) "red")
                 (checked-p (checked-color morph))
                 ((mouse-is-over morph) (mouse-over-color morph))
                 (t (color morph)))))
    ;; Indicator box
    (draw-box-rect bx by bs bs fill)
    (set-rgba (border-color morph))
    (cairo:set-line-width 1.5)
    (cairo:rectangle (+ bx 0.5) (+ by 0.5) (1- bs) (1- bs))
    (cairo:stroke)
    ;; Checkmark when checked
    (when checked-p
      (set-rgba "black")
      (cairo:set-line-width 2.2)
      (cairo:move-to (+ bx (* 0.22 bs)) (+ by (* 0.52 bs)))
      (cairo:line-to (+ bx (* 0.44 bs)) (+ by (* 0.74 bs)))
      (cairo:line-to (+ bx (* 0.80 bs)) (+ by (* 0.26 bs)))
      (cairo:stroke))
    ;; Label text to the right of the box
    (let ((lbl (label morph)))
      (when (and lbl (plusp (length lbl)))
        (render-prepare-to-show-text morph)
        (multiple-value-bind (family size slant weight default-color)
            (resolve-font-spec morph)
          (declare (ignore family slant weight))
          (set-rgba default-color)
          (cairo:move-to (+ bx bs 8) (font-baseline-y size))
          (cairo:show-text lbl))))))

;;; ------------ radio buttons & group -----------------------------------------
(defun select-radio-button (group button)
  "Select BUTTON in GROUP, clearing the previous selection and recording damage on both."
  (let ((prev (selected-button group)))
    (when (and prev (not (eq prev button)))
      (record-morph-damage prev))
    (setf (selected-button group) button
          (selected-value group) (and button (radio-value button)))
    (when button
      (record-morph-damage button))
    (when (on-change group)
      (funcall (on-change group) (selected-value group)))
    button))

(defun make-radio-button (group label value &key tooltip
                                                (font '(:family "Ubuntu Mono" :size 15 :color "black")))
  "Create a RADIO-BUTTON-MORPH bound to GROUP and VALUE."
  (let ((btn nil))
    (setf btn (make-instance 'radio-button-morph
                             :group group
                             :value value
                             :label label
                             :tooltip tooltip
                             :font font
                             :state-selector (lambda () (eq (selected-button group) btn))
                             :action-selector (lambda () (select-radio-button group btn))))
    (setf (buttons group) (append (buttons group) (list btn)))
    btn))

(defmethod render ((morph radio-button-morph))
  (let* ((ext (extent morph))
         (h (if ext (y ext) 22))
         (bs (box-size morph))
         (r (/ bs 2.0))
         (cx (+ 2 r))
         (cy (max r (/ h 2.0)))
         (selected-p (and (state-selector morph)
                          (funcall (state-selector morph))))
         (fill (cond
                 ((is-pressed morph) "red")
                 ((mouse-is-over morph) (mouse-over-color morph))
                 (t (color morph)))))
    ;; Outer circle
    (cairo:new-sub-path)
    (cairo:arc cx cy r 0.0 (* 2.0 pi))
    (set-rgba fill)
    (cairo:fill-preserve)
    (set-rgba (border-color morph))
    (cairo:set-line-width 1.5)
    (cairo:stroke)
    ;; Inner dot when selected
    (when selected-p
      (cairo:new-sub-path)
      (cairo:arc cx cy (* r 0.5) 0.0 (* 2.0 pi))
      (set-rgba "black")
      (cairo:fill-path))
    ;; Label text to the right
    (let ((lbl (label morph)))
      (when (and lbl (plusp (length lbl)))
        (render-prepare-to-show-text morph)
        (multiple-value-bind (family size slant weight default-color)
            (resolve-font-spec morph)
          (declare (ignore family slant weight))
          (set-rgba default-color)
          (cairo:move-to (+ 2 bs 8) (font-baseline-y size))
          (cairo:show-text lbl))))))

(defun draw-button-label (morph text)
  "Draw TEXT centered horizontally and vertically inside MORPH's extent."
  (render-prepare-to-show-text morph)
  (multiple-value-bind (family size slant weight default-color)
      (resolve-font-spec morph)
    (declare (ignore family slant weight))
    (let* ((str (or text ""))
           (ext (and (typep morph 'boxed-morph) (extent morph)))
           (w (if (and ext (x ext)) (x ext) 0))
           (h (if (and ext (y ext)) (y ext) 0))
           (ctx (active-cairo-context)))
      (multiple-value-bind (text-w text-h)
          (if ctx
              (multiple-value-bind (xb yb width height) (cairo:text-extents str)
                (declare (ignore xb yb))
                (values (or width 0) (or height 0)))
              (values 0 0))
        (let* ((offset-x (if (and (> w 0) (> text-w 0))
                             (max 0.0 (/ (- w text-w) 2.0))
                             0.0))
               (offset-y (if (and (> h 0) (> text-h 0))
                             (max (font-baseline-y size)
                                  (+ (/ (- h text-h) 2.0) text-h))
                             (font-baseline-y size))))
          (cairo:move-to offset-x offset-y)
          (set-rgba default-color)
          (cairo:show-text str))))))

(defmethod render ((morph pluggable-button-morph))
  (let* ((enabled-p (button-enabled-p morph))
         (toggled-p (and enabled-p
                         (state-selector morph)
                         (funcall (state-selector morph))))
         (fill (cond
                 ((not enabled-p) "light gray")
                 ((is-pressed morph) "red")
                 ((mouse-is-over morph) (or (mouse-over-color morph) (color morph)))
                 (toggled-p (or (mouse-over-color morph) "lime"))
                 (t (color morph)))))
    (draw-button-box morph fill))
  (draw-button-label morph (label morph)))

;;; ------------ image morph ---------------------------------------------------
(defun ensure-image-surface (morph)
  "Load and cache a Cairo PNG surface for MORPH when IMAGE-PATH is set."
  (let* ((path (and (slot-boundp morph 'image-path) (image-path morph)))
         (resolved (and path (probe-file path)))
         (surf (and (slot-boundp morph 'image-surface) (image-surface morph))))
    (cond
      (surf surf)
      (resolved
       (setf (image-surface morph)
             (cairo:image-surface-create-from-png (namestring resolved))))
      (t nil))))

(defmethod render ((morph image-morph))
  (call-next-method)
  (let* ((ext (extent morph))
         (w (and ext (x ext)))
         (h (and ext (y ext)))
         (surf (and (active-cairo-context) (ensure-image-surface morph))))
    (when (and surf w h (> w 0) (> h 0))
      (let ((img-w (cairo:image-surface-get-width surf))
            (img-h (cairo:image-surface-get-height surf)))
        (when (and img-w img-h (> img-w 0) (> img-h 0))
          (cairo:save)
          (unwind-protect
               (progn
                 (cairo:scale (/ w (float img-w)) (/ h (float img-h)))
                 (cairo:set-source-surface surf 0 0)
                 (cairo:rectangle 0 0 img-w img-h)
                 (cairo:fill-path))
            (cairo:restore)))))))

(defun snapshot-world-png (world png-path &key width height)
  "Render WORLD offscreen via RENDER-WORLD and write a PNG to PNG-PATH."
  (let* ((ext (and world (typep world 'world-morph) (extent world)))
         (w (or width (and ext (x ext)) 600))
         (h (or height (and ext (y ext)) 400)))
    (mc:render-world-snapshot world
                              #'render-world
                              :width w
                              :height h
                              :png-path png-path)))
