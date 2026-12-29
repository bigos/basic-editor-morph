(in-package #:basic-editor-morph)

;;; Frame damage is latched on MC:DISPLAY-HOST (MC:LATCH-FRAME-DAMAGE /
;;; MC:CONSUME-FRAME-DAMAGE) across GTK4:WIDGET-QUEUE-DRAW so async draw
;;; callbacks see the queued rects while MC:FLUSH-DAMAGE preserves its
;;; synchronous UNWIND-PROTECT contract for MC:ACTIVE-DAMAGE-RECTS.

(defclass gtk4-editor-host (mc:display-host)
  ((morph :initarg :morph :accessor gtk4-host-morph)
   (gtk-app :initform nil :accessor gtk4-host-gtk-app)
   (window :initform nil :accessor gtk4-host-window)
   (drawing-area :initform nil :accessor gtk4-host-drawing-area)
   (host-id :initform nil :accessor gtk4-host-id)
   (focused-p :initform nil :accessor gtk4-host-focused-p)
   (close-approved-p :initform nil :accessor gtk4-host-close-approved-p))
  (:documentation "Thin GTK4/Cairo display-host adapter for BASIC-EDITOR-MORPH."))

(defvar *gtk4-hosts* (make-hash-table :test #'eql))
(defvar *gtk4-host-id-counter* 0)
(defvar *gtk4-async-callbacks* (make-hash-table :test #'eql))
(defvar *gtk4-async-callback-counter* 0)
(defvar *gtk4-dialog-labels* (make-hash-table :test #'eql))
(defvar *gtk4-dialog-label-counter* 0)

(defun %register-gtk4-host (host)
  (let ((id (incf *gtk4-host-id-counter*)))
    (setf (gethash id *gtk4-hosts*) host
          (gtk4-host-id host) id)
    id))

(defun %register-gtk4-async-callback (callback)
  (let ((id (incf *gtk4-async-callback-counter*)))
    (setf (gethash id *gtk4-async-callbacks*) callback)
    id))

(defun %take-gtk4-async-callback (user-data)
  (let* ((id (cffi:pointer-address user-data))
         (callback (gethash id *gtk4-async-callbacks*)))
    (remhash id *gtk4-async-callbacks*)
    callback))

(defun %register-gtk4-dialog-label (morph)
  (let ((id (incf *gtk4-dialog-label-counter*)))
    (setf (gethash id *gtk4-dialog-labels*) morph)
    id))

(defun %drop-gtk4-dialog-label (id)
  (when id
    (remhash id *gtk4-dialog-labels*)))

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
  (mc:latch-frame-damage host damage-rects)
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
             (title (format nil "~A~A — basic-editor-morph"
                            dirty
                            (file-namestring (pathname path)))))
        (%gtk-window-set-title win title)))))

(defun %note-morph-damage (host morph &optional rect)
  (multiple-value-bind (w h) (mc:host-dimensions host)
    (bm:record-morph-damage morph)
    (if rect
        (let ((clamped (mc:clamp-damage-rect rect w h)))
          (when clamped
            (mc:note-damage host clamped)))
        (mc:note-full-damage host w h))
    (%sync-window-title host)
    (mc:flush-damage host)))

(defun %gtk-request-host-close (host)
  (let ((window (gtk4-host-window host)))
    (if window
        (gtk4:window-close window)
        (%gtk-application-quit (gtk4-host-gtk-app host)))))

(defun %make-gtk4-host-ops (host morph)
  (make-editor-host-ops
   :confirm-discard-fn
   (lambda (prompt callback)
     (let ((buf (editor-morph-buffer morph)))
       (if (and buf (buffer-modified-p buf))
           (%gtk-confirm-discard-dialog (gtk4-host-window host) prompt callback)
           (funcall callback t))))
   :quit-fn (lambda () (%gtk-request-host-close host))
   :clipboard-get-fn
   (lambda (callback)
     (%gtk-clipboard-read-text (gtk4-host-window host) callback))
   :clipboard-set-fn
   (lambda (text)
     (%gtk-clipboard-write-text (gtk4-host-window host) (or text "")))
   :open-dialog-fn
   (lambda (callback)
     (%gtk-open-file-dialog (gtk4-host-window host) callback))
   :save-dialog-fn
   (lambda (callback &key title initial-folder initial-file)
     (%gtk-save-file-dialog (gtk4-host-window host)
                            callback
                            :title title
                            :initial-folder initial-folder
                            :initial-file initial-file))
   :about-dialog-fn
   (lambda (spec)
     (%gtk-about-dialog (gtk4-host-window host) spec))
   :help-dialog-fn
   (lambda (spec)
     (%gtk-help-dialog (gtk4-host-window host) spec))
   :steal-focus-fn
   (lambda (_morph)
     (declare (ignore _morph))
     (mc:focus-host host))))

(defun %gtk4-draw-frame (host cr width height)
  (multiple-value-bind (host-width host-height) (mc:host-dimensions host)
    (unless (and (= width host-width)
                 (= height host-height))
      (mc:set-host-dimensions host width height)))
  (multiple-value-bind (damage full-redraw-p)
      (mc:consume-frame-damage host)
    (declare (ignore full-redraw-p))
    (let* ((morph (gtk4-host-morph host))
           (previous-active-damage (mc:active-damage-rects host)))
      (setf (mc:active-damage-rects host) damage)
      (unwind-protect
           (let ((cairo:*context*
                   (make-instance 'cairo:context
                                  :pointer cr
                                  :width width
                                  :height height
                                  :pixel-based-p nil)))
             (if damage
                 (mc:with-damage-clip (damage)
                   (render-editor-content morph))
                 (render-editor-content morph)))
        (setf (mc:active-damage-rects host) previous-active-damage)))))

(cffi:defcallback %gtk4-draw-func :void ((area :pointer)
                                         (cr :pointer)
                                         (width :int)
                                         (height :int)
                                         (user-data :pointer))
  (declare (ignore area))
  (let ((host (gethash (cffi:pointer-address user-data) *gtk4-hosts*)))
    (when host
      (handler-case
          (%gtk4-draw-frame host cr width height)
        (error (err)
          (format *error-output*
                  "~&[basic-editor-morph] GTK draw callback failed: ~A~%"
                  err))))))

(cffi:defcallback %gtk4-dialog-label-draw-func :void ((area :pointer)
                                                      (cr :pointer)
                                                      (width :int)
                                                      (height :int)
                                                      (user-data :pointer))
  (declare (ignore area))
  (let ((label (gethash (cffi:pointer-address user-data) *gtk4-dialog-labels*)))
    (when label
      (handler-case
          (let ((cairo:*context*
                  (make-instance 'cairo:context
                                 :pointer cr
                                 :width width
                                 :height height
                                 :pixel-based-p nil))
                (ext (bm:ensure-extent label)))
            (setf (bm:x ext) width
                  (bm:y ext) height)
            (bm:render label))
        (error (err)
          (format *error-output*
                  "~&[basic-editor-morph] GTK dialog label draw failed: ~A~%"
                  err))))))

(defun %gtk-key-entered-text (keyval)
  (let ((codepoint (gdk:keyval-to-unicode keyval)))
    (if (and (integerp codepoint)
             (plusp codepoint)
             (<= codepoint #x10ffff)
             (not (<= #xd800 codepoint #xdfff)))
        (let ((character (code-char codepoint)))
          (if character (string character) ""))
        "")))

(defun %gtk-key-modifiers (state)
  (append (when (logbitp 0 state) '(:shift))
          (when (logbitp 2 state) '(:ctrl))
          (when (logbitp 3 state) '(:alt))))

(defun %gtk-install-key-controller (host window)
  (let ((controller (gtk4:make-event-controller-key))
        (morph (gtk4-host-morph host)))
    (gtk4:widget-add-controller window controller)
    (gtk4:connect controller "key-pressed"
                  (lambda (event-controller keyval keycode state)
                    (declare (ignore event-controller))
                    (%set-gtk-host-focus host t)
                    (when (editor-handle-key morph
                                             (%gtk-key-entered-text keyval)
                                             (or (gdk:keyval-name keyval) "")
                                             keycode
                                             (%gtk-key-modifiers state))
                      (%note-morph-damage host morph)
                      t)))))

(defun %gtk-install-focus-controller (host window)
  (let ((controller (gtk4:make-event-controller-focus)))
    (gtk4:widget-add-controller window controller)
    (gtk4:connect controller "enter"
                  (lambda (event-controller)
                    (declare (ignore event-controller))
                    (%set-gtk-host-focus host t)))
    (gtk4:connect controller "leave"
                  (lambda (event-controller)
                    (declare (ignore event-controller))
                    (%set-gtk-host-focus host nil)))))

(defun %gtk-install-canvas-controllers (host canvas)
  (let ((morph (gtk4-host-morph host)))
    (let ((controller (gtk4:make-event-controller-motion)))
      (gtk4:widget-add-controller canvas controller)
      (gtk4:connect controller "motion"
                    (lambda (event-controller x y)
                      (declare (ignore event-controller))
                      (editor-handle-mouse-motion morph x y))))

    (let ((controller (gtk4:make-event-controller-scroll
                       :flags (logior gtk4:+event-controller-scroll-flags-vertical+
                                      gtk4:+event-controller-scroll-flags-horizontal+))))
      (gtk4:widget-add-controller canvas controller)
      (gtk4:connect controller "scroll"
                    (lambda (event-controller dx dy)
                      (let* ((event (ignore-errors
                                      (gtk4:event-controller-current-event event-controller)))
                             (state (or (and event
                                             (ignore-errors (gdk:event-modifier-state event)))
                                        0))
                             (mods (%gtk-key-modifiers state)))
                        (when (editor-handle-scroll morph dx dy mods)
                          (%note-morph-damage host morph)
                          t)))))

    (let ((controller (gtk4:make-gesture-click)))
      (setf (gtk4:gesture-single-button controller) 0)
      (gtk4:widget-add-controller canvas controller)
      (gtk4:connect controller "pressed"
                    (lambda (gesture _press-count x y)
                      (declare (ignore _press-count))
                      (editor-handle-mouse-button
                       morph
                       :pressed
                       (gtk4:gesture-single-current-button gesture)
                       x
                       y)))
      (gtk4:connect controller "released"
                    (lambda (gesture _press-count x y)
                      (declare (ignore _press-count))
                      (editor-handle-mouse-button
                       morph
                       :released
                       (gtk4:gesture-single-current-button gesture)
                       x
                       y)
                      (%note-morph-damage host morph))))

    (gtk4:connect canvas "resize"
                  (lambda (widget width height)
                    (declare (ignore widget))
                    (editor-handle-resize morph width height)
                    (multiple-value-bind (host-width host-height)
                        (mc:host-dimensions host)
                      (unless (and (= width host-width)
                                   (= height host-height))
                        (mc:set-host-dimensions host width height)))
                    (%note-morph-damage host morph)))))

(defun %gtk-confirm-discard-dialog (parent prompt callback)
  (check-type callback function)
  (let* ((dialog (gtk4:make-window))
         (content (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                 :spacing 12))
         (buttons (gtk4:make-box :orientation gtk4:+orientation-horizontal+
                                 :spacing 8))
         (message-area (gtk4:make-drawing-area))
         (message-morph (make-instance 'bm:label-morph
                                       :contents prompt
                                       :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                       :color nil
                                       :extent (make-instance 'bm:extent :x 360 :y 40)))
         (label-id (%register-gtk4-dialog-label message-morph))
         (cancel (gtk4:make-button :label "Cancel"))
         (discard (gtk4:make-button :label "Discard"))
         (finished-p nil))
    (flet ((finish (discard-p)
             (unless finished-p
               (setf finished-p t)
               (%drop-gtk4-dialog-label label-id)
               (funcall callback discard-p))))
      (setf (gtk4:window-title dialog) "Unsaved Changes"
            (gtk4:window-modal-p dialog) t
            (gtk4:window-child dialog) content
            (gtk4:widget-size-request message-area) (list 360 40)
            (gtk4:drawing-area-draw-func message-area)
            (list (cffi:callback %gtk4-dialog-label-draw-func)
                  (cffi:make-pointer label-id)
                  (cffi:null-pointer)))
      (when parent
        (setf (gtk4:window-transient-for dialog) parent))
      (gtk4:box-append content message-area)
      (gtk4:box-append buttons cancel)
      (gtk4:box-append buttons discard)
      (gtk4:box-append content buttons)
      (gtk4:connect cancel "clicked"
                    (lambda (button)
                      (declare (ignore button))
                      (finish nil)
                      (gtk4:window-close dialog)))
      (gtk4:connect discard "clicked"
                    (lambda (button)
                      (declare (ignore button))
                      (finish t)
                      (gtk4:window-close dialog)))
      (gtk4:connect dialog "close-request"
                    (lambda (window)
                      (declare (ignore window))
                      (finish nil)
                      nil))
      (gtk4:connect dialog "destroy"
                    (lambda (widget)
                      (declare (ignore widget))
                      (finish nil)))
      (gtk4:window-present dialog))))

(defun %gtk-help-dialog (parent spec)
  "Show a modal window listing SPEC's :SHORTCUTS ((BINDING . DESCRIPTION) ...)."
  (let* ((dialog (gtk4:make-window))
         (content (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                 :spacing 12))
         (title (or (getf spec :title) "Help"))
         (shortcuts (getf spec :shortcuts))
         (text (with-output-to-string (out)
                 (dolist (pair shortcuts)
                   (format out "~12A  ~A~%" (car pair) (cdr pair)))))
         (label (gtk4:make-label :str text))
         (close (gtk4:make-button :label "Close")))
    (setf (gtk4:window-title dialog) title
          (gtk4:window-modal-p dialog) t
          (gtk4:window-child dialog) content
          (gtk4:widget-margin-start label) 12
          (gtk4:widget-margin-end label) 12
          (gtk4:widget-margin-top label) 12
          (gtk4:widget-margin-bottom label) 12)
    (when parent
      (setf (gtk4:window-transient-for dialog) parent))
    (gtk4:box-append content label)
    (gtk4:box-append content close)
    (gtk4:connect close "clicked"
                  (lambda (button)
                    (declare (ignore button))
                    (gtk4:window-close dialog)))
    (gtk4:window-present dialog)
    dialog))

(defun %set-gtk-host-focus (host focused-p)
  (unless (eql (gtk4-host-focused-p host) focused-p)
    (setf (gtk4-host-focused-p host) focused-p)
    (%note-morph-damage host (gtk4-host-morph host))))

(defun %gtk-create-window (host app width height)
  (let* ((window (gtk4:make-application-window :application app))
         (canvas (gtk4:make-drawing-area))
         (host-id (gtk4-host-id host)))
    (setf (gtk4-host-window host) window
          (gtk4-host-drawing-area host) canvas
          (gtk4:window-title window) "untitled.txt — basic-editor-morph"
          (gtk4:window-default-size window) (list width height)
          (gtk4:widget-vexpand-p canvas) t
          (gtk4:widget-hexpand-p canvas) t
          (gtk4:widget-focusable-p canvas) t
          (gtk4:drawing-area-draw-func canvas)
          (list (cffi:callback %gtk4-draw-func)
                (cffi:make-pointer host-id)
                (cffi:null-pointer))
          (gtk4:window-child window) canvas)
    (%gtk-install-key-controller host window)
    (%gtk-install-focus-controller host window)
    (%gtk-install-canvas-controllers host canvas)
    (gtk4:connect window "close-request"
                  (lambda (widget)
                    (declare (ignore widget))
                    (let* ((morph (gtk4-host-morph host))
                           (buf (and morph (editor-morph-buffer morph)))
                           (ops (and morph (editor-morph-host-ops morph))))
                      (if (and buf
                               ops
                               (buffer-modified-p buf)
                               (not (gtk4-host-close-approved-p host)))
                          (progn
                            (host-confirm-discard
                             ops
                             "Discard unsaved changes?"
                             (lambda (discard-p)
                               (when discard-p
                                 (setf (gtk4-host-close-approved-p host) t)
                                 (gtk4:window-close window))))
                            t)
                          nil))))
    (%sync-window-title host)
    (gtk4:window-present window)
    (mc:focus-host host)
    window))

(defun %gtk-run-editor-application (host morph width height)
  (declare (ignore morph))
  (let* ((host-id (%register-gtk4-host host))
         (app (gtk4:make-application
               :application-id "org.bigos.basic-editor-morph"
               :flags gio:+application-flags-flags-none+))
         (status nil))
    (setf (gtk4-host-gtk-app host) app)
    (unwind-protect
         (progn
           (gtk4:connect app "activate"
                         (lambda (application)
                           (unless (gtk4-host-window host)
                             (%gtk-create-window host application width height))))
           (setf status (gtk4:application-run app nil)))
      (remhash host-id *gtk4-hosts*)
      (setf (gtk4-host-gtk-app host) nil
            (gtk4-host-window host) nil
            (gtk4-host-drawing-area host) nil
            (gtk4-host-id host) nil)
      (gobj:object-unref app))
    status))

(defun %gtk-application-quit (app)
  (when app
    (gio:application-quit app)))

(defun %gtk-window-set-title (window title)
  (when window
    (setf (gtk4:window-title window) title)))

(defun %gtk-widget-queue-draw (widget)
  (when widget
    (gtk4:widget-queue-draw widget)))

(defun %gtk-widget-grab-focus (widget)
  (when widget
    (unless (gtk4:widget-focusable-p widget)
      (setf (gtk4:widget-focusable-p widget) t))
    (gtk4:widget-grab-focus widget)))

(defun %gtk-active-clipboard (window)
  (let ((display (and window (gtk4:widget-display window))))
    (and display (gdk:display-clipboard display))))

(cffi:defcfun ("g_type_from_name" %gtk-g-type-from-name) :uint64
  (name :string))

(defun %gtk-clipboard-write-text (window text)
  (check-type text string)
  (let ((clipboard (%gtk-active-clipboard window)))
    (when clipboard
      (let* ((string-gtype (%gtk-g-type-from-name "gchararray"))
             (value (gir::make-gvalue string-gtype)))
        (unwind-protect
             (progn
               (gir::gvalue-set value text)
               (gdk:clipboard-set clipboard value))
          (gir::gvalue-free value))))
    text))

(defun %gtk-cancelled-error-p (condition)
  (and (typep condition 'gir::gerror)
       (= (gir::gerror-code condition)
          gio:+io-error-enum-cancelled+)))

(defun %gtk-call-async-callback (callback value operation)
  (handler-case
      (funcall callback value)
    (error (err)
      (format *error-output*
              "~&[basic-editor-morph] GTK ~A callback failed: ~A~%"
              operation
              err))))

(cffi:defcallback %gtk-clipboard-read-func :void ((source-object :pointer)
                                                  (result :pointer)
                                                  (user-data :pointer))
  (let ((callback (%take-gtk4-async-callback user-data)))
    (when callback
      (multiple-value-bind (text error)
          (handler-case
              (let* ((clipboard (gobj:pointer-object source-object 'gdk:clipboard))
                     (async-result (gobj:pointer-object result 'gio:async-result)))
                (values (gdk:clipboard-read-text-finish clipboard async-result) nil))
            (error (err)
              (values nil err)))
        (when (and error (not (%gtk-cancelled-error-p error)))
          (format *error-output*
                  "~&[basic-editor-morph] GTK clipboard read failed: ~A~%"
                  error))
        (%gtk-call-async-callback callback text "clipboard-read")))))

(defun %gtk-clipboard-read-text (window callback)
  (check-type callback function)
  (let ((clipboard (%gtk-active-clipboard window)))
    (if clipboard
        (let* ((id (%register-gtk4-async-callback callback))
               (user-data (cffi:make-pointer id)))
          (gdk:clipboard-read-text-async
           clipboard
           (cffi:null-pointer)
           (cffi:callback %gtk-clipboard-read-func)
           user-data))
        (funcall callback nil))))

(defun %gtk-complete-file-dialog (source-object result finish-function user-data)
  (let ((callback (%take-gtk4-async-callback user-data)))
    (when callback
      (multiple-value-bind (path error)
          (handler-case
              (let* ((dialog (gobj:pointer-object source-object 'gtk4:file-dialog))
                     (async-result (gobj:pointer-object result 'gio:async-result))
                     (file (funcall finish-function dialog async-result)))
                (values (and file (gio:file-path file)) nil))
            (error (err)
              (values nil err)))
        (when (and error (not (%gtk-cancelled-error-p error)))
          (format *error-output*
                  "~&[basic-editor-morph] GTK file dialog completed with an error: ~A~%"
                  error))
        (%gtk-call-async-callback callback path "file-dialog")))))

(cffi:defcallback %gtk-open-file-dialog-func :void ((source-object :pointer)
                                                    (result :pointer)
                                                    (user-data :pointer))
  (%gtk-complete-file-dialog source-object
                             result
                             #'gtk4:file-dialog-open-finish
                             user-data))

(cffi:defcallback %gtk-save-file-dialog-func :void ((source-object :pointer)
                                                    (result :pointer)
                                                    (user-data :pointer))
  (%gtk-complete-file-dialog source-object
                             result
                             #'gtk4:file-dialog-save-finish
                             user-data))

(defun %gtk-open-file-dialog (window callback &key title initial-folder)
  (check-type callback function)
  (let ((dialog (gtk4:make-file-dialog)))
    (when title
      (setf (gir:property dialog 'title) title))
    (when initial-folder
      (setf (gir:property dialog 'initial-folder)
            (gio:file-new-for-path initial-folder)))
    (let* ((id (%register-gtk4-async-callback callback))
           (user-data (cffi:make-pointer id)))
      (gtk4:file-dialog-open dialog
                             (or window (cffi:null-pointer))
                             (cffi:null-pointer)
                             (cffi:callback %gtk-open-file-dialog-func)
                             user-data))))

(defun %gtk-save-file-dialog (window callback &key title initial-folder initial-file)
  (check-type callback function)
  (let ((dialog (gtk4:make-file-dialog)))
    (when title
      (setf (gir:property dialog 'title) title))
    (when initial-folder
      (setf (gir:property dialog 'initial-folder)
            (gio:file-new-for-path initial-folder)))
    (when initial-file
      (setf (gir:property dialog 'initial-file)
            (gio:file-new-for-path initial-file)))
    (let* ((id (%register-gtk4-async-callback callback))
           (user-data (cffi:make-pointer id)))
      (gtk4:file-dialog-save dialog
                             (or window (cffi:null-pointer))
                             (cffi:null-pointer)
                             (cffi:callback %gtk-save-file-dialog-func)
                             user-data))))

(defun %gtk-about-dialog (parent spec)
  (let ((dialog (gtk4:make-about-dialog)))
    (setf (gtk4:about-dialog-authors dialog) (getf spec :authors)
          (gtk4:about-dialog-website dialog) (getf spec :website)
          (gtk4:about-dialog-program-name dialog)
          (or (getf spec :program-name) "basic-editor-morph")
          (gtk4:about-dialog-comments dialog) (getf spec :comments)
          (gtk4:about-dialog-license dialog) (getf spec :license)
          (gtk4:about-dialog-system-information dialog)
          (getf spec :system-information)
          (gtk4:about-dialog-logo-icon-name dialog)
          (getf spec :logo-icon-name)
          (gtk4:window-modal-p dialog) t)
    (when parent
      (setf (gtk4:window-transient-for dialog) parent))
    (gtk4:window-present dialog)))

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
          (basic-editor-morph-app::%save-buffer-to-host
           m buf
           :on-complete (lambda (_path)
                          (declare (ignore _path))
                          (%sync-window-title host)))))
  (setf (%on-open-hook morph)
        (lambda (m buf)
          (basic-editor-morph-app::%open-file-into-editor
           m buf
           (lambda (_path)
             (declare (ignore _path))
             (%invalidate-editor-layout m)
             (%note-morph-damage host m))))))

(defun run-gtk4-editor-shell (morph)
  "Create and run the standalone GTK4/Cairo editor window for MORPH."
  (multiple-value-bind (width height)
      (%morph-extent-wh morph :default-w 800 :default-h 600)
    (let ((host (make-instance 'gtk4-editor-host
                               :morph morph
                               :width width
                               :height height)))
      (%set-morph-extent-wh morph width height)
      (%install-morph-hooks host morph)
      (%gtk-run-editor-application host morph width height))))

(basic-editor-morph-app:set-standalone-shell #'run-gtk4-editor-shell)

(defun %install-morph-hooks (host morph)
  (let ((prev-save (%on-save-hook morph))
        (prev-open (%on-open-hook morph)))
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
            (basic-editor-morph-app::%save-buffer-to-host
             m buf
             :on-complete (lambda (path)
                            (%sync-window-title host)
                            (when (functionp prev-save)
                              (funcall prev-save m buf))
                            path))))
    (setf (%on-open-hook morph)
          (lambda (m buf)
            (basic-editor-morph-app::%open-file-into-editor
             m buf
             (lambda (path)
               (%invalidate-editor-layout m)
               (%note-morph-damage host m)
               (when (functionp prev-open)
                 (funcall prev-open m buf))
               path))))))
