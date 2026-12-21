(in-package #:basic-editor-morph)

(defclass gtk4-editor-host (mc:display-host)
  ((morph :initarg :morph :accessor gtk4-host-morph)
   (gtk-app :initform nil :accessor gtk4-host-gtk-app)
   (window :initform nil :accessor gtk4-host-window)
   (drawing-area :initform nil :accessor gtk4-host-drawing-area)
   (focused-p :initform t :accessor gtk4-host-focused-p))
  (:documentation "Thin GTK4/Cairo display-host adapter for BASIC-EDITOR-MORPH."))

(defun %morph-extent-wh (morph &key (default-w 480) (default-h 260))
  (let ((ext (bm:extent morph)))
    (values (or (and ext (bm:x ext)) default-w)
            (or (and ext (bm:y ext)) default-h))))

(defun %set-morph-extent-wh (morph width height)
  (let ((ext (bm:ensure-extent morph)))
    (setf (bm:x ext) width
          (bm:y ext) height)
    (%invalidate-editor-layout morph)))

(defmethod mc:request-redraw ((host gtk4-editor-host) &optional damage-rects)
  (declare (ignore damage-rects))
  (let ((area (gtk4-host-drawing-area host)))
    (when area
      (%gtk-widget-queue-draw area))))

(defmethod mc:focus-host ((host gtk4-editor-host))
  (let ((area (gtk4-host-drawing-area host)))
    (when area
      (setf (gtk4-host-focused-p host) t)
      (%gtk-widget-grab-focus area))))

(defmethod mc:set-host-dimensions :after ((host gtk4-editor-host) width height)
  (let ((morph (gtk4-host-morph host)))
    (when morph
      (%set-morph-extent-wh morph width height)
      (bm:record-morph-damage morph)
      (mc:note-full-damage host width height)
      (mc:flush-damage host))))

(defun %sync-window-title (host)
  (let* ((win (gtk4-host-window host))
         (morph (gtk4-host-morph host))
         (buf (and morph (editor-morph-buffer morph))))
    (when (and win buf)
      (let* ((path (or (buffer-file-path buf) "untitled.txt"))
             (dirty (if (buffer-modified-p buf) "*" ""))
             (title (format nil "~A~A — basic-editor-morph" dirty (file-namestring path))))
        (%gtk-window-set-title win title)))))

(defun %note-morph-damage (host morph &optional rect)
  (let ((w (mc:host-width host))
        (h (mc:host-height host)))
    (bm:record-morph-damage morph)
    (if rect
        (let ((clamped (mc:clamp-damage-rect rect w h)))
          (when clamped
            (mc:note-damage host clamped)))
        (mc:note-full-damage host w h))
    (%sync-window-title host)
    (mc:flush-damage host)))

(defun %make-gtk4-host-ops (host morph)
  "Override clipboard and dialog hooks on top of standalone host-ops."
  (let ((base (make-standalone-host-ops morph)))
    (make-editor-host-ops
     :confirm-discard-fn (lambda (prompt)
                           (let ((buf (editor-morph-buffer morph)))
                             (if (and buf (buffer-modified-p buf))
                                 (%gtk-confirm-discard-dialog (gtk4-host-window host) prompt)
                                 t)))
     :quit-fn (lambda ()
                (let ((app (gtk4-host-gtk-app host)))
                  (if app
                      (%gtk-application-quit app)
                      (host-quit base))))
     :clipboard-get-fn (lambda (callback)
                         (%gtk-clipboard-read-text
                          (gtk4-host-window host)
                          (lambda (text)
                            (when callback
                              (funcall callback (or text ""))))))
     :clipboard-set-fn (lambda (text)
                         (%gtk-clipboard-write-text (gtk4-host-window host) (or text "")))
     :open-dialog-fn (lambda ()
                       (%gtk-open-file-dialog (gtk4-host-window host)))
     :save-dialog-fn (lambda (&key title initial-folder initial-file)
                       (%gtk-save-file-dialog (gtk4-host-window host)
                                               :title title
                                               :initial-folder initial-folder
                                               :initial-file initial-file))
     :about-dialog-fn (lambda (spec)
                        (%gtk-about-dialog (gtk4-host-window host) spec))
     :steal-focus-fn (lambda (_morph)
                       (declare (ignore _morph))
                       (mc:focus-host host)))))

(defun %gtk4-draw-frame (host cr width height)
  (mc:set-host-dimensions host width height)
  (let ((morph (gtk4-host-morph host))
        (damage (mc:active-damage-rects host)))
    (let ((cairo:*context* cr))
      (if damage
          (mc:with-damage-clip (damage)
            (render-editor-content morph))
          (render-editor-content morph)))))

(defun %install-morph-hooks (host morph)
  (setf (editor-morph-host-ops morph) (%make-gtk4-host-ops host morph))
  (setf (%on-change-hook morph)
        (lambda (m _buf)
          (declare (ignore _buf))
          (%note-morph-damage host m)))
  (setf (%on-cursor-move-hook morph)
        (lambda (m _buf)
          (declare (ignore _buf))
          (%note-morph-damage host m)))
  (setf (%on-save-hook morph)
        (lambda (m buf)
          (%save-buffer-to-host m buf)
          (%sync-window-title host))))

(defun run-gtk4-editor-shell (morph)
  "Create and run the standalone GTK4/Cairo editor window for MORPH."
  (multiple-value-bind (w h) (%morph-extent-wh morph :default-w 800 :default-h 600)
    (let ((host (make-instance 'gtk4-editor-host
                               :morph morph
                               :width w
                               :height h)))
      (%set-morph-extent-wh morph w h)
      (%install-morph-hooks host morph)
      (%gtk-run-editor-application host morph w h)
      0)))

(set-standalone-shell #'run-gtk4-editor-shell)
