(in-package #:basic-editor-morph)

(defclass gtk4-editor-host (mc:display-host)
  ((morph :initarg :morph :accessor gtk4-host-morph)
   (gtk-app :initform nil :accessor gtk4-host-gtk-app)
   (window :initform nil :accessor gtk4-host-window)
   (drawing-area :initform nil :accessor gtk4-host-drawing-area)
   (focused-p :initform t :accessor gtk4-host-focused-p))
  (:documentation "Thin GTK4/Cairo display-host adapter for BASIC-EDITOR-MORPH."))

(defmethod mc:request-redraw ((host gtk4-editor-host) &optional damage-rects)
  (declare (ignore damage-rects))
  (let ((area (gtk4-host-drawing-area host)))
    (when area
      ;; Replace with your binding's queue-draw call:
      (%gtk-widget-queue-draw area))))

(defmethod mc:focus-host ((host gtk4-editor-host))
  (let ((area (gtk4-host-drawing-area host)))
    (when area
      (setf (gtk4-host-focused-p host) t)
      (%gtk-widget-grab-focus area))))

(defmethod mc:set-host-dimensions :after ((host gtk4-editor-host) width height)
  (let ((morph (gtk4-host-morph host)))
    (when morph
      (editor-handle-resize morph width height)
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
    (if rect
        (let ((clamped (mc:clamp-damage-rect rect w h)))
          (when clamped
            (mc:note-damage host clamped)))
        (mc:note-full-damage host w h))
    (%sync-window-title host)
    (mc:flush-damage host)))

(defun %make-gtk4-host-ops (host morph)
  "Override clipboard and async save/discard hooks on top of standalone host-ops."
  (let ((base (make-standalone-host-ops morph)))
    (make-editor-host-ops
     :confirm-discard (lambda ()
                        (let ((buf (editor-morph-buffer morph)))
                          (if (and buf (buffer-modified-p buf))
                              (%gtk-confirm-discard-dialog (gtk4-host-window host) buf)
                              t)))
     :quit (lambda ()
             (let ((app (gtk4-host-gtk-app host)))
               (if app
                   (%gtk-application-quit app)
                   (host-quit base))))
     :clipboard-get (lambda (callback)
                      (%gtk-clipboard-read-text
                       (gtk4-host-window host)
                       (lambda (text)
                         (funcall callback (or text "")))))
     :clipboard-set (lambda (text)
                      (%gtk-clipboard-write-text (gtk4-host-window host) (or text "")))
     :open-dialog (lambda (callback)
                    (%gtk-open-file-dialog (gtk4-host-window host) callback))
     :save-dialog (lambda (&key initial-file callback)
                    (let ((chosen (%gtk-save-file-dialog (gtk4-host-window host) initial-file)))
                      (when callback
                        (funcall callback chosen))
                      chosen))
     :about-dialog (lambda ()
                     (%gtk-about-dialog (gtk4-host-window host)))
     :steal-focus (lambda ()
                    (mc:focus-host host)))))

(defun %gtk4-draw-frame (host cr width height)
  (mc:set-host-dimensions host width height)
  (let ((morph (gtk4-host-morph host))
        (damage (mc:active-damage-rects host)))
    (let ((cairo:*context* cr))
      (if damage
          (mc:with-damage-clip (damage)
            (render-editor-content morph width height))
          (render-editor-content morph width height)))))

(defun %install-morph-hooks (host morph)
  (setf (editor-morph-host-ops morph) (%make-gtk4-host-ops host morph))
  (setf (on-editor-change morph)
        (lambda (m)
          (%note-morph-damage host m)))
  (setf (on-editor-cursor-move morph)
        (lambda (m)
          (%note-morph-damage host m)))
  (setf (on-editor-save morph)
        (lambda (m buf)
          (%save-buffer-to-host m buf)
          (%sync-window-title host))))

(defun run-gtk4-editor-shell (morph)
  "Create and run the standalone GTK4/Cairo editor window for MORPH."
  (let* ((w (or (editor-morph-width morph) 800))
         (h (or (editor-morph-height morph) 600))
         (host (make-instance 'gtk4-editor-host
                              :morph morph
                              :width w
                              :height h)))
    (%install-morph-hooks host morph)
    ;; Wire GtkApplication -> GtkWindow -> GtkDrawingArea + controllers here,
    ;; calling %gtk4-draw-frame from the draw callback and %note-morph-damage
    ;; after key/button/motion/scroll/resize handlers.
    (%gtk-run-editor-application host morph w h)
    0))

(set-standalone-shell #'run-gtk4-editor-shell)
