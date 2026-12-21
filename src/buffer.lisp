(in-package #:basic-editor-morph)

(defparameter *default-max-undo-history* 200)

(defclass/std editor-buffer ()
  ((rope :std (sy:rope "") :accessor buffer-rope)
   (cursor-pos :std 0 :type integer :accessor buffer-cursor-pos)
   (goal-col :std nil :type (or null integer) :accessor buffer-goal-col)
   (selection-anchor :std nil :type (or null integer) :accessor buffer-selection-anchor)
   (modified-p :std nil :type boolean :accessor buffer-modified-p)
   (file-path :std nil :type (or null string) :accessor buffer-file-path)
   (undo-stack :std '() :accessor buffer-undo-stack)
   (redo-stack :std '() :accessor buffer-redo-stack)
   (max-undo :std *default-max-undo-history* :type integer :accessor buffer-max-undo)))

(defun make-editor-buffer (&key (text "") file-path (max-undo *default-max-undo-history*))
  (let ((buf (make-instance 'editor-buffer
                            :rope (sy:rope (if (stringp text) text ""))
                            :cursor-pos 0
                            :file-path file-path
                            :max-undo (max 1 max-undo))))
    (setf (buffer-modified-p buf) nil)
    buf))

(defun buffer-string (buffer)
  (sy:rope-string (buffer-rope buffer)))

(defun buffer-length (buffer)
  (%rope-length (buffer-rope buffer)))

(defun %clamp-pos (buffer pos)
  (max 0 (min (or pos 0) (buffer-length buffer))))

(defun %snapshot-buffer (buffer)
  (list :text (buffer-string buffer)
        :cursor-pos (buffer-cursor-pos buffer)
        :goal-col (buffer-goal-col buffer)
        :selection-anchor (buffer-selection-anchor buffer)
        :modified-p (buffer-modified-p buffer)))

(defun %push-undo (buffer)
  (let ((entry (%snapshot-buffer buffer))
        (stack (cons (%snapshot-buffer buffer) (buffer-undo-stack buffer)))
        (limit (buffer-max-undo buffer)))
    (declare (ignore entry))
    (when (> (length stack) limit)
      (setf stack (subseq stack 0 limit)))
    (setf (buffer-undo-stack buffer) stack
          (buffer-redo-stack buffer) '())))

(defun %restore-snapshot (buffer snap)
  (let* ((str (or (getf snap :text) ""))
         (len (length str))
         (pos (max 0 (min (or (getf snap :cursor-pos) 0) len)))
         (anchor (getf snap :selection-anchor)))
    (setf (buffer-rope buffer) (sy:rope str)
          (buffer-cursor-pos buffer) pos
          (buffer-goal-col buffer) (getf snap :goal-col)
          (buffer-selection-anchor buffer) (and anchor (max 0 (min anchor len)))
          (buffer-modified-p buffer) (not (null (getf snap :modified-p))))))

(defun buffer-clear-selection (buffer)
  (setf (buffer-selection-anchor buffer) nil))

(defun buffer-select-all (buffer)
  (let ((len (buffer-length buffer)))
    (if (plusp len)
        (setf (buffer-selection-anchor buffer) 0
              (buffer-cursor-pos buffer) len
              (buffer-goal-col buffer) nil)
        (buffer-clear-selection buffer))))

(defun buffer-selection-range (buffer)
  (let ((anchor (buffer-selection-anchor buffer))
        (cur (buffer-cursor-pos buffer)))
    (when anchor
      (let ((start (min anchor cur))
            (end (max anchor cur)))
        (when (< start end)
          (values start end))))))

(defun buffer-selected-text (buffer)
  (multiple-value-bind (start end) (buffer-selection-range buffer)
    (when start
      (subseq (buffer-string buffer) start end))))

(defun %splice-buffer (buffer start end insert-str &key (record-undo-p t))
  (let* ((rope (buffer-rope buffer))
         (len (%rope-length rope))
         (s (max 0 (min start len)))
         (e (max s (min end len)))
         (ins (or insert-str ""))
         (changed-p (or (< s e) (plusp (length ins)))))
    (when changed-p
      (when record-undo-p
        (%push-undo buffer))
      (setf (buffer-rope buffer) (%rope-splice rope s e ins)
            (buffer-cursor-pos buffer) (+ s (length ins))
            (buffer-goal-col buffer) nil
            (buffer-selection-anchor buffer) nil
            (buffer-modified-p buffer) t)
      t)))

(defun buffer-set-text (buffer text &key file-path (mark-modified-p nil))
  (let ((str (if (stringp text) text "")))
    (setf (buffer-rope buffer) (sy:rope str)
          (buffer-cursor-pos buffer) 0
          (buffer-goal-col buffer) nil
          (buffer-selection-anchor buffer) nil
          (buffer-undo-stack buffer) '()
          (buffer-redo-stack buffer) '()
          (buffer-modified-p buffer) (not (null mark-modified-p)))
    (when file-path
      (setf (buffer-file-path buffer) file-path))
    buffer))

(defun buffer-clear (buffer)
  (buffer-set-text buffer "" :mark-modified-p nil))

(defun buffer-insert (buffer text)
  (when (and (stringp text) (plusp (length text)))
    (let ((normalized (cl-ppcre-free-newlines text)))
      (multiple-value-bind (sel-s sel-e) (buffer-selection-range buffer)
        (if sel-s
            (%splice-buffer buffer sel-s sel-e normalized)
            (let ((pos (%clamp-pos buffer (buffer-cursor-pos buffer))))
              (%splice-buffer buffer pos pos normalized)))))))

(defun cl-ppcre-free-newlines (str)
  "Normalize CRLF and CR line endings to LF."
  (with-output-to-string (out)
    (loop with i = 0
          with n = (length str)
          while (< i n)
          for ch = (char str i)
          do (cond
               ((char= ch #\Return)
                (write-char #\Newline out)
                (if (and (< (1+ i) n) (char= (char str (1+ i)) #\Newline))
                    (incf i 2)
                    (incf i)))
               (t
                (write-char ch out)
                (incf i))))))

(defun buffer-delete-range (buffer start end)
  (multiple-value-bind (sel-s sel-e) (buffer-selection-range buffer)
    (declare (ignore sel-s sel-e))
    (%splice-buffer buffer start end "")))

(defun buffer-delete-backward (buffer)
  (multiple-value-bind (sel-s sel-e) (buffer-selection-range buffer)
    (if sel-s
        (%splice-buffer buffer sel-s sel-e "")
        (let ((pos (%clamp-pos buffer (buffer-cursor-pos buffer))))
          (when (plusp pos)
            (%splice-buffer buffer (1- pos) pos ""))))))

(defun buffer-delete-forward (buffer)
  (multiple-value-bind (sel-s sel-e) (buffer-selection-range buffer)
    (if sel-s
        (%splice-buffer buffer sel-s sel-e "")
        (let ((pos (%clamp-pos buffer (buffer-cursor-pos buffer))))
          (when (< pos (buffer-length buffer))
            (%splice-buffer buffer pos (1+ pos) ""))))))

(defun buffer-can-undo-p (buffer)
  (not (null (buffer-undo-stack buffer))))

(defun buffer-can-redo-p (buffer)
  (not (null (buffer-redo-stack buffer))))

(defun buffer-undo (buffer)
  (when (buffer-undo-stack buffer)
    (let ((prev (pop (buffer-undo-stack buffer))))
      (push (%snapshot-buffer buffer) (buffer-redo-stack buffer))
      (%restore-snapshot buffer prev)
      t)))

(defun buffer-redo (buffer)
  (when (buffer-redo-stack buffer)
    (let ((next (pop (buffer-redo-stack buffer))))
      (push (%snapshot-buffer buffer) (buffer-undo-stack buffer))
      (%restore-snapshot buffer next)
      t)))

(defun %rope-length (rope)
  (let ((fn (find-symbol "ROPE-LENGTH" :sycamore)))
    (if (and fn (fboundp fn))
        (funcall fn rope)
        (length (sy:rope-string rope)))))

(defun %rope-subseq (rope start end)
  (let* ((len (%rope-length rope))
         (s (max 0 (min start len)))
         (e (max s (min end len)))
         (sub-fn (or (find-symbol "ROPE-SUBSEQ" :sycamore)
                     (find-symbol "ROPE-SUBSTRING" :sycamore))))
    (cond
      ((>= s e) (sy:rope ""))
      ((and sub-fn (fboundp sub-fn))
       (handler-case (funcall sub-fn rope s e)
         (error () (sy:rope (subseq (sy:rope-string rope) s e)))))
      (t (sy:rope (subseq (sy:rope-string rope) s e))))))

(defun %rope-concat (&rest ropes)
  (let ((cat-fn (or (find-symbol "ROPE-CONCAT" :sycamore)
                    (find-symbol "ROPE-APPEND" :sycamore))))
    (cond
      ((null ropes) (sy:rope ""))
      ((= (length ropes) 1) (first ropes))
      ((and cat-fn (fboundp cat-fn))
       (handler-case (reduce cat-fn ropes)
         (error ()
           (sy:rope (apply #'concatenate 'string
                           (mapcar #'sy:rope-string ropes))))))
      (t
       (sy:rope (apply #'concatenate 'string
                       (mapcar #'sy:rope-string ropes)))))))

(defun %rope-splice (rope start end insert-str)
  (let* ((len (%rope-length rope))
         (s (max 0 (min start len)))
         (e (max s (min end len)))
         (prefix (%rope-subseq rope 0 s))
         (suffix (%rope-subseq rope e len))
         (middle (sy:rope (or insert-str ""))))
    (%rope-concat prefix middle suffix)))
