(in-package #:basic-editor-morph)

(defvar *syncing-scrollbars-p* nil
  "Dynamic re-entrancy guard preventing feedback loops between editor scroll offsets
and child scrollbar-morph callbacks.")

(defclass/std basic-editor-morph (bm:pluggable-scroll-pane)
  ((buffer :std (make-editor-buffer) :accessor editor-morph-buffer)
   (host-ops :std (make-headless-editor-host-ops) :accessor editor-morph-host-ops)
   (search-state :std (make-editor-search-state) :accessor editor-morph-search)
   (wrap-mode :std :wrap :accessor editor-morph-wrap-mode)
   (wrap-column :std 80 :accessor editor-morph-wrap-column)
   (first-line :std 0 :type integer :accessor editor-morph-first-line)
   (first-col :std 0 :type integer :accessor editor-morph-first-col)
   (font-size :std 16 :type integer :accessor editor-morph-font-size)
   (read-only-p :std nil :type boolean :accessor editor-morph-read-only-p)
   (show-status-p :std t :type boolean :accessor editor-morph-show-status-p)
   (dragging-p :std nil :type boolean :accessor editor-morph-dragging-p)
   (cached-layout :std nil :accessor %editor-cached-layout)
   (on-change :std nil :accessor %on-change-hook)
   (on-cursor-move :std nil :accessor %on-cursor-move-hook)
   (on-save :std nil :accessor %on-save-hook)
   (on-open :std nil :accessor %on-open-hook)))

(defun %editor-v-scrollbar-callback (morph)
  (lambda (_sb value)
    (declare (ignore _sb))
    (unless *syncing-scrollbars-p*
      (multiple-value-bind (_vis-lines _vis-cols max-first-line _max-fc)
          (%editor-visible-bounds morph)
        (declare (ignore _vis-lines _vis-cols _max-fc))
        (let ((new-fl (max 0 (min max-first-line (round value)))))
          (unless (= new-fl (editor-morph-first-line morph))
            (setf (editor-morph-first-line morph) new-fl)
            (bm:record-morph-damage morph)))))))

(defun %editor-h-scrollbar-callback (morph)
  (lambda (_sb value)
    (declare (ignore _sb))
    (unless *syncing-scrollbars-p*
      (multiple-value-bind (_vis-lines _vis-cols _max-fl max-first-col)
          (%editor-visible-bounds morph)
        (declare (ignore _vis-lines _vis-cols _max-fl))
        (let ((new-fc (if (eq (editor-morph-wrap-mode morph) :wrap)
                          0
                          (max 0 (min max-first-col (round value))))))
          (unless (= new-fc (editor-morph-first-col morph))
            (setf (editor-morph-first-col morph) new-fc)
            (bm:record-morph-damage morph)))))))

(defun %install-editor-scrollbars (morph)
  "Attach reusable vertical and horizontal scrollbar-morph submorphs to MORPH."
  (let* ((vbar (or (and (slot-boundp morph 'bm:v-scroll-bar)
                        (bm:v-scroll-bar morph))
                   (make-instance 'bm:scrollbar-morph
                                  :orientation :vertical
                                  :thickness 14)))
         (hbar (or (and (slot-boundp morph 'bm:h-scroll-bar)
                        (bm:h-scroll-bar morph))
                   (make-instance 'bm:scrollbar-morph
                                  :orientation :horizontal
                                  :thickness 14))))
    (setf (bm:orientation vbar) :vertical
          (bm:orientation hbar) :horizontal
          (bm:on-scroll vbar) (%editor-v-scrollbar-callback morph)
          (bm:on-scroll hbar) (%editor-h-scrollbar-callback morph)
          (bm:v-scroll-bar morph) vbar
          (bm:h-scroll-bar morph) hbar
          (bm:hides-scroll-bars morph) :auto)
    (bm:with-deferred-layout ()
      (unless (member vbar (bm:submorphs morph) :test #'eq)
        (bm:add-morph morph vbar))
      (unless (member hbar (bm:submorphs morph) :test #'eq)
        (bm:add-morph morph hbar)))))

(defun %sync-scrollbars-from-editor (morph)
  "Push editor layout/viewport ranges and current scroll offsets into child scrollbars
without re-triggering their ON-SCROLL callbacks."
  (let* ((vbar (and (slot-boundp morph 'bm:v-scroll-bar) (bm:v-scroll-bar morph)))
         (hbar (and (slot-boundp morph 'bm:h-scroll-bar) (bm:h-scroll-bar morph)))
         (layout (editor-layout-now morph))
         (row-count (editor-layout-row-count layout))
         (max-col (editor-layout-max-col layout))
         (wrap-p (eq (editor-morph-wrap-mode morph) :wrap)))
    (multiple-value-bind (vis-lines vis-cols _max-fl _max-fc)
        (%editor-visible-bounds morph)
      (declare (ignore _max-fl _max-fc))
      (let ((*syncing-scrollbars-p* t))
        (when vbar
          (bm:set-scrollbar-range vbar row-count vis-lines
                                  :page-size (max 1 vis-lines)
                                  :step-size 1)
          (bm:set-scrollbar-value vbar (editor-morph-first-line morph) :notify-p nil))
        (when hbar
          (if wrap-p
              (progn
                (bm:set-scrollbar-range hbar 0 0 :page-size 1 :step-size 1)
                (bm:set-scrollbar-value hbar 0 :notify-p nil))
              (progn
                (bm:set-scrollbar-range hbar max-col vis-cols
                                        :page-size (max 1 vis-cols)
                                        :step-size 1)
                (bm:set-scrollbar-value hbar (editor-morph-first-col morph)
                                        :notify-p nil))))))))

(defmethod initialize-instance :after ((morph basic-editor-morph)
                                       &key (buffer nil buffer-p)
                                         (host-ops nil host-ops-p)
                                         (search-state nil search-state-p))
  (setf (editor-morph-buffer morph)
        (if buffer-p buffer (make-editor-buffer))
        (editor-morph-host-ops morph)
        (if host-ops-p host-ops (make-headless-editor-host-ops))
        (editor-morph-search morph)
        (if search-state-p search-state (make-editor-search-state))
        (%editor-cached-layout morph) nil)
  (unless (slot-boundp morph 'bm:color)
    (setf (bm:color morph) "white"))
  (unless (slot-boundp morph 'bm:border-color)
    (setf (bm:border-color morph) "gray"))
  (%install-editor-scrollbars morph)
  (%sync-scrollbars-from-editor morph))

(defmethod bm:accepts-keyboard-focus-p ((morph basic-editor-morph))
  t)

(defgeneric on-editor-change (morph buffer)
  (:method ((morph basic-editor-morph) buffer)
    (let ((fn (%on-change-hook morph)))
      (when (functionp fn)
        (funcall fn morph buffer)))))

(defgeneric on-editor-cursor-move (morph buffer)
  (:method ((morph basic-editor-morph) buffer)
    (let ((fn (%on-cursor-move-hook morph)))
      (when (functionp fn)
        (funcall fn morph buffer)))))

(defgeneric on-editor-save (morph buffer)
  (:method ((morph basic-editor-morph) buffer)
    (let ((fn (%on-save-hook morph)))
      (when (functionp fn)
        (funcall fn morph buffer)))))

(defgeneric on-editor-open (morph buffer)
  (:method ((morph basic-editor-morph) buffer)
    (let ((fn (%on-open-hook morph)))
      (when (functionp fn)
        (funcall fn morph buffer)))))

(defun editor-open (morph)
  (on-editor-open morph (editor-morph-buffer morph)))

(defun editor-save (morph)
  (on-editor-save morph (editor-morph-buffer morph)))

(defun editor-save-as (morph)
  (let ((buf (editor-morph-buffer morph))
        (ops (editor-morph-host-ops morph)))
    (host-save-dialog
     ops
     (lambda (path)
       (when path
         (setf (buffer-file-path buf) path)
         (on-editor-save morph buf)))
     :title "Save As"
     :initial-file (or (and (buffer-file-path buf)
                            (file-namestring (pathname (buffer-file-path buf))))
                       "untitled.txt"))))

(defun %invalidate-editor-layout (morph)
  (setf (%editor-cached-layout morph) nil))

(defun editor-layout-now (morph)
  (or (%editor-cached-layout morph)
      (let ((layout (compute-editor-layout
                     (buffer-string (editor-morph-buffer morph))
                     :wrap-mode (editor-morph-wrap-mode morph)
                     :wrap-column (editor-morph-wrap-column morph))))
        (setf (%editor-cached-layout morph) layout)
        layout)))

(defun %editor-char-metrics (morph)
  (let* ((size (max 8 (or (editor-morph-font-size morph) 16)))
         (char-w (max 6 (round (* size 0.6))))
         (line-h (max (+ size 4) (round (* size 1.35)))))
    (values char-w line-h)))

(defun %editor-scrollbar-thickness (morph axis)
  (let* ((vbar (and (slot-boundp morph 'bm:v-scroll-bar) (bm:v-scroll-bar morph)))
         (hbar (and (slot-boundp morph 'bm:h-scroll-bar) (bm:h-scroll-bar morph)))
         (layout (editor-layout-now morph))
         (size (max 8 (or (editor-morph-font-size morph) 16)))
         (char-w (max 6 (round (* size 0.6))))
         (line-h (max (+ size 4) (round (* size 1.35))))
         (ext (bm:extent morph))
         (w (if (and ext (bm:x ext)) (bm:x ext) 800))
         (h (if (and ext (bm:y ext)) (bm:y ext) 600))
         (status-h (if (editor-morph-show-status-p morph) 24 0))
         (gutter-w 44)
         (pad-x 8)
         (pad-y 6)
         (v-thick (if vbar (max 1 (round (or (bm:thickness vbar) 14))) 14))
         (h-thick (if hbar (max 1 (round (or (bm:thickness hbar) 14))) 14))
         (row-count (editor-layout-row-count layout))
         (max-col (editor-layout-max-col layout))
         (wrap-p (eq (editor-morph-wrap-mode morph) :wrap)))
    (flet ((vis-lines-for (reserve-h)
             (let ((body-h (max 20 (- h status-h reserve-h))))
               (max 1 (floor (max 16 (- body-h (* 2 pad-y))) (max 1 line-h)))))
           (vis-cols-for (reserve-w)
             (let ((body-w (max 20 (- w reserve-w))))
               (max 1 (floor (max 20 (- body-w gutter-w (* 2 pad-x))) (max 1 char-w))))))
      (let* ((show-v (and vbar (> row-count (vis-lines-for 0))))
             (show-h (and hbar
                          (not wrap-p)
                          (> max-col (vis-cols-for (if show-v v-thick 0)))))
             (show-v (and vbar
                          (> row-count (vis-lines-for (if show-h h-thick 0))))))
        (ecase axis
          (:vertical (if show-v v-thick 0))
          (:horizontal (if show-h h-thick 0)))))))

(defun %editor-viewport-metrics (morph)
  (let* ((ext (bm:extent morph))
         (w (if (and ext (bm:x ext)) (bm:x ext) 800))
         (h (if (and ext (bm:y ext)) (bm:y ext) 600))
         (status-h (if (editor-morph-show-status-p morph) 24 0))
         (v-sb-w (%editor-scrollbar-thickness morph :vertical))
         (h-sb-h (%editor-scrollbar-thickness morph :horizontal))
         (gutter-w 44)
         (pad-x 8)
         (pad-y 6)
         (body-h (max 20 (- h status-h h-sb-h)))
         (body-w (max 20 (- w v-sb-w)))
         (inner-w (max 20 (- body-w gutter-w (* 2 pad-x))))
         (inner-h (max 16 (- body-h (* 2 pad-y)))))
    (multiple-value-bind (char-w line-h) (%editor-char-metrics morph)
      (values w h status-h gutter-w pad-x pad-y body-h inner-w inner-h char-w line-h))))

(defun %editor-visible-bounds (morph)
  "Return (VALUES vis-lines vis-cols max-first-line max-first-col) for MORPH."
  (let ((layout (editor-layout-now morph)))
    (multiple-value-bind (_w _h _sh _gw _px _py _bh inner-w inner-h char-w line-h)
        (%editor-viewport-metrics morph)
      (declare (ignore _w _h _sh _gw _px _py _bh))
      (let* ((vis-lines (max 1 (floor inner-h (max 1 line-h))))
             (vis-cols (max 1 (floor inner-w (max 1 char-w))))
             (max-first-line (max 0 (- (editor-layout-row-count layout) vis-lines)))
             (max-first-col (if (eq (editor-morph-wrap-mode morph) :wrap)
                                0
                                (max 0 (- (editor-layout-max-col layout) vis-cols)))))
        (values vis-lines vis-cols max-first-line max-first-col)))))

(defun %clamp-scroll-offsets (morph)
  "Clamp FIRST-LINE and FIRST-COL to valid viewport bounds. Returns T if changed."
  (multiple-value-bind (_vis-lines _vis-cols max-first-line max-first-col)
      (%editor-visible-bounds morph)
    (declare (ignore _vis-lines _vis-cols))
    (let* ((old-fl (editor-morph-first-line morph))
           (old-fc (editor-morph-first-col morph))
           (new-fl (max 0 (min max-first-line old-fl)))
           (new-fc (max 0 (min max-first-col old-fc)))
           (changed-p (or (/= new-fl old-fl) (/= new-fc old-fc))))
      (when changed-p
        (setf (editor-morph-first-line morph) new-fl
              (editor-morph-first-col morph) new-fc))
      (%sync-scrollbars-from-editor morph)
      changed-p)))

(defun %ensure-cursor-visible (morph)
  (let* ((buf (editor-morph-buffer morph))
         (layout (editor-layout-now morph))
         (pos (buffer-cursor-pos buf)))
    (multiple-value-bind (row col) (pos-to-row-col layout pos)
      (multiple-value-bind (vis-lines vis-cols _max-fl _max-fc)
          (%editor-visible-bounds morph)
        (declare (ignore _max-fl _max-fc))
        (let ((fl (editor-morph-first-line morph))
              (fc (editor-morph-first-col morph)))
          (cond
            ((< row fl)
             (setf (editor-morph-first-line morph) row))
            ((>= row (+ fl vis-lines))
             (setf (editor-morph-first-line morph) (max 0 (- row vis-lines -1)))))
          (if (eq (editor-morph-wrap-mode morph) :wrap)
              (setf (editor-morph-first-col morph) 0)
              (cond
                ((< col fc)
                 (setf (editor-morph-first-col morph) col))
                ((>= col (+ fc vis-cols))
                 (setf (editor-morph-first-col morph) (max 0 (- col vis-cols -1))))))))
      (%clamp-scroll-offsets morph))))

(defun %notify-cursor-move (morph)
  (%ensure-cursor-visible morph)
  (on-editor-cursor-move morph (editor-morph-buffer morph))
  (bm:record-morph-damage morph))

(defun %notify-change (morph)
  (%invalidate-editor-layout morph)
  (%ensure-cursor-visible morph)
  (on-editor-change morph (editor-morph-buffer morph))
  (bm:record-morph-damage morph))

(defun editor-move-cursor-pos (morph pos)
  (let ((buf (editor-morph-buffer morph)))
    (setf (buffer-cursor-pos buf) (%clamp-pos buf pos)
          (buffer-goal-col buf) nil)
    (%notify-cursor-move morph)))

(defun %step-cursor-by-col (morph delta-row)
  (let* ((buf (editor-morph-buffer morph))
         (layout (editor-layout-now morph))
         (pos (buffer-cursor-pos buf)))
    (multiple-value-bind (row col) (pos-to-row-col layout pos)
      (let* ((target-row (+ row delta-row))
             (goal (or (buffer-goal-col buf) col)))
        (when (and (>= target-row 0)
                   (< target-row (editor-layout-row-count layout)))
          (setf (buffer-goal-col buf) goal
                (buffer-cursor-pos buf) (row-col-to-pos layout target-row goal))
          (%notify-cursor-move morph))))))

(defun editor-move-left (morph &key extend-selection-p)
  (let* ((buf (editor-morph-buffer morph))
         (pos (buffer-cursor-pos buf)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) pos))
        (buffer-clear-selection buf))
    (when (plusp pos)
      (setf (buffer-cursor-pos buf) (1- pos)
            (buffer-goal-col buf) nil))
    (%notify-cursor-move morph)))

(defun editor-move-right (morph &key extend-selection-p)
  (let* ((buf (editor-morph-buffer morph))
         (pos (buffer-cursor-pos buf))
         (len (buffer-length buf)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) pos))
        (buffer-clear-selection buf))
    (when (< pos len)
      (setf (buffer-cursor-pos buf) (1+ pos)
            (buffer-goal-col buf) nil))
    (%notify-cursor-move morph)))

(defun editor-move-up (morph &key extend-selection-p)
  (let ((buf (editor-morph-buffer morph)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) (buffer-cursor-pos buf)))
        (buffer-clear-selection buf))
    (%step-cursor-by-col morph -1)))

(defun editor-move-down (morph &key extend-selection-p)
  (let ((buf (editor-morph-buffer morph)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) (buffer-cursor-pos buf)))
        (buffer-clear-selection buf))
    (%step-cursor-by-col morph 1)))

(defun editor-move-home (morph &key extend-selection-p)
  (let* ((buf (editor-morph-buffer morph))
         (layout (editor-layout-now morph)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) (buffer-cursor-pos buf)))
        (buffer-clear-selection buf))
    (multiple-value-bind (row _col) (pos-to-row-col layout (buffer-cursor-pos buf))
      (declare (ignore _col))
      (setf (buffer-cursor-pos buf) (row-col-to-pos layout row 0)
            (buffer-goal-col buf) nil))
    (%notify-cursor-move morph)))

(defun editor-move-end (morph &key extend-selection-p)
  (let* ((buf (editor-morph-buffer morph))
         (layout (editor-layout-now morph))
         (row-obj (layout-row-for-pos layout (buffer-cursor-pos buf))))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) (buffer-cursor-pos buf)))
        (buffer-clear-selection buf))
    (when row-obj
      (setf (buffer-cursor-pos buf)
            (+ (visual-row-home row-obj) (visual-row-max-col layout row-obj))
            (buffer-goal-col buf) nil))
    (%notify-cursor-move morph)))

(defun editor-move-doc-start (morph &key extend-selection-p)
  (let ((buf (editor-morph-buffer morph)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) (buffer-cursor-pos buf)))
        (buffer-clear-selection buf))
    (setf (buffer-cursor-pos buf) 0
          (buffer-goal-col buf) nil)
    (%notify-cursor-move morph)))

(defun editor-move-doc-end (morph &key extend-selection-p)
  (let ((buf (editor-morph-buffer morph)))
    (if extend-selection-p
        (unless (buffer-selection-anchor buf)
          (setf (buffer-selection-anchor buf) (buffer-cursor-pos buf)))
        (buffer-clear-selection buf))
    (setf (buffer-cursor-pos buf) (buffer-length buf)
          (buffer-goal-col buf) nil)
    (%notify-cursor-move morph)))

(defun editor-toggle-wrap (morph)
  (setf (editor-morph-wrap-mode morph)
        (if (eq (editor-morph-wrap-mode morph) :wrap) :trim :wrap))
  (when (eq (editor-morph-wrap-mode morph) :wrap)
    (setf (editor-morph-first-col morph) 0))
  (%invalidate-editor-layout morph)
  (%ensure-cursor-visible morph)
  (%clamp-scroll-offsets morph)
  (bm:record-morph-damage morph)
  (editor-morph-wrap-mode morph))

(defmethod (setf editor-morph-wrap-mode) :after (value (morph basic-editor-morph))
  (declare (ignore value))
  (when (eq (editor-morph-wrap-mode morph) :wrap)
    (setf (editor-morph-first-col morph) 0))
  (%invalidate-editor-layout morph)
  (%sync-scrollbars-from-editor morph))

(defun editor-copy (morph)
  (let ((selected (buffer-selected-text (editor-morph-buffer morph))))
    (when selected
      (host-clipboard-set (editor-morph-host-ops morph) selected)
      selected)))

(defun editor-cut (morph)
  (unless (editor-morph-read-only-p morph)
    (let* ((buf (editor-morph-buffer morph))
           (selected (buffer-selected-text buf)))
      (when selected
        (host-clipboard-set (editor-morph-host-ops morph) selected)
        (multiple-value-bind (s e) (buffer-selection-range buf)
          (buffer-delete-range buf s e))
        (%notify-change morph)
        selected))))

(defun editor-paste (morph)
  (unless (editor-morph-read-only-p morph)
    (host-clipboard-get
     (editor-morph-host-ops morph)
     (lambda (text)
       (when (and (stringp text) (plusp (length text)))
         (buffer-insert (editor-morph-buffer morph) text)
         (%notify-change morph))))))

(defun editor-morph-status-text (morph)
  (let* ((buf (editor-morph-buffer morph))
         (st (editor-morph-search morph)))
    (if (search-active-p st)
        (format nil "Find: ~A" (search-query st))
        (let* ((layout (editor-layout-now morph))
               (row-obj (layout-row-for-pos layout (buffer-cursor-pos buf))))
          (multiple-value-bind (row col) (pos-to-row-col layout (buffer-cursor-pos buf))
            (let ((logical-line (if row-obj
                                    (visual-row-logical-line row-obj)
                                    (1+ row))))
              (format nil "~A~A  L~D:C~D  [~A]~A"
                      (if (buffer-modified-p buf) "*" " ")
                      (or (and (buffer-file-path buf)
                               (file-namestring (pathname (buffer-file-path buf))))
                          "[No Name]")
                      logical-line
                      (1+ col)
                      (editor-morph-wrap-mode morph)
                      (if (editor-morph-read-only-p morph) "  RO" ""))))))))
