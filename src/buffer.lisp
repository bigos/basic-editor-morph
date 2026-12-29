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
   (max-undo :std *default-max-undo-history* :type integer :accessor buffer-max-undo)
   (coalescing-p :std nil :type boolean :accessor %buffer-coalescing-p)
   (last-insert-pos :std nil :type (or null integer) :accessor %buffer-last-insert-pos)))

;;; --- Sycamore rope compatibility helpers ---

(defun %sycamore-fn (&rest names)
  (loop for name in names
        for sym = (find-symbol name :sycamore)
        when (and sym (fboundp sym))
          return sym))

(defparameter *rope-length-fn*
  (%sycamore-fn "ROPE-LENGTH" "ROPE-SIZE" "LENGTH"))

(defparameter *rope-subseq-fn*
  (%sycamore-fn "ROPE-SUBSEQ" "ROPE-SUBSTRING" "SUBSEQ"))

(defparameter *rope-concat-fn*
  (%sycamore-fn "ROPE-CONCAT" "ROPE-APPEND" "CONCAT"))

(defun %ensure-rope (value)
  (cond
    ((typep value 'sy:rope) value)
    ((stringp value) (sy:rope value))
    (t (sy:rope ""))))

(defun %rope-length (rope)
  (let ((r (%ensure-rope rope)))
    (if *rope-length-fn*
        (handler-case (funcall *rope-length-fn* r)
          (error () (length (sy:rope-string r))))
        (length (sy:rope-string r)))))

(defun %rope-subseq (rope start end)
  (let* ((r (%ensure-rope rope))
         (len (%rope-length r))
         (s (max 0 (min start len)))
         (e (max s (min end len))))
    (cond
      ((>= s e) (sy:rope ""))
      (*rope-subseq-fn*
       (handler-case
           (let ((sub (funcall *rope-subseq-fn* r s e)))
             (%ensure-rope sub))
         (error ()
           (sy:rope (subseq (sy:rope-string r) s e)))))
      (t
       (sy:rope (subseq (sy:rope-string r) s e))))))

(defun %rope-concat-two (left right)
  (let ((l (%ensure-rope left))
        (r (%ensure-rope right)))
    (cond
      ((zerop (%rope-length l)) r)
      ((zerop (%rope-length r)) l)
      (*rope-concat-fn*
       (handler-case
           (%ensure-rope (funcall *rope-concat-fn* l r))
         (error ()
           (sy:rope (concatenate 'string
                                 (sy:rope-string l)
                                 (sy:rope-string r))))))
      (t
       (sy:rope (concatenate 'string
                             (sy:rope-string l)
                             (sy:rope-string r)))))))

(defun %rope-concat (&rest ropes)
  (cond
    ((null ropes) (sy:rope ""))
    ((null (rest ropes)) (%ensure-rope (first ropes)))
    (t (reduce #'%rope-concat-two ropes))))

(defun %rope-splice (rope start end insert-str)
  (let* ((r (%ensure-rope rope))
         (len (%rope-length r))
         (s (max 0 (min start len)))
         (e (max s (min end len)))
         (prefix (%rope-subseq r 0 s))
         (suffix (%rope-subseq r e len))
         (middle (sy:rope (or insert-str ""))))
    (%rope-concat prefix middle suffix)))

(defun %normalize-newlines (str)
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

;;; --- Buffer operations ---

(defun make-editor-buffer (&key (text "") file-path (max-undo *default-max-undo-history*))
  (let ((buf (make-instance 'editor-buffer
                            :rope (sy:rope (if (stringp text) (%normalize-newlines text) ""))
                            :cursor-pos 0
                            :file-path file-path
                            :max-undo (max 1 max-undo))))
    (setf (buffer-modified-p buf) nil)
    buf))

(defun buffer-string (buffer)
  (sy:rope-string (%ensure-rope (buffer-rope buffer))))

(defun buffer-length (buffer)
  (%rope-length (buffer-rope buffer)))

(defun %clamp-pos (buffer pos)
  (max 0 (min (or pos 0) (buffer-length buffer))))

(defun %snapshot-buffer (buffer)
  (list :rope (%ensure-rope (buffer-rope buffer))
        :cursor-pos (buffer-cursor-pos buffer)
        :goal-col (buffer-goal-col buffer)
        :selection-anchor (buffer-selection-anchor buffer)
        :modified-p (buffer-modified-p buffer)))

(defun %push-undo (buffer)
  (let* ((stack (cons (%snapshot-buffer buffer) (buffer-undo-stack buffer)))
         (limit (max 1 (buffer-max-undo buffer))))
    (when (> (length stack) limit)
      (setf stack (subseq stack 0 limit)))
    (setf (buffer-undo-stack buffer) stack
          (buffer-redo-stack buffer) '())))

(defun %push-undo-coalescing (buffer start end insert-len)
  "Push an undo snapshot, or coalesce consecutive single-char inserts."
  (let ((coalescable (and (eql start end)
                          (eql insert-len 1)
                          (%buffer-coalescing-p buffer)
                          (eql start (%buffer-last-insert-pos buffer)))))
    (when (and coalescable (buffer-undo-stack buffer))
      ;; Replace the most recent undo snapshot with the current state before
      ;; this character, keeping the original pre-run snapshot at the bottom.
      (let* ((current (pop (buffer-undo-stack buffer)))
             (updated (list :rope (getf current :rope)
                            :cursor-pos (getf current :cursor-pos)
                            :goal-col (getf current :goal-col)
                            :selection-anchor (getf current :selection-anchor)
                            :modified-p (getf current :modified-p))))
        (declare (ignore updated))
        ;; Actually, to coalesce we just want to NOT push a new snapshot and
        ;; instead advance the coalescing position. The original pre-run snapshot
        ;; remains at the top of the stack.
        (push current (buffer-undo-stack buffer))
        (setf (%buffer-last-insert-pos buffer) (1+ start)
              (%buffer-coalescing-p buffer) t)
        (setf (buffer-redo-stack buffer) '())
        (return-from %push-undo-coalescing nil)))
    ;; Not coalescable: push a fresh snapshot and reset tracking.
    (%push-undo buffer)
    (setf (%buffer-coalescing-p buffer) (and (eql start end)
                                             (eql insert-len 1))
          (%buffer-last-insert-pos buffer) (if (and (eql start end)
                                                    (eql insert-len 1))
                                               (1+ start)
                                               nil))))

(defun %restore-snapshot (buffer snap)
  (let* ((rope (cond
                 ((getf snap :rope) (%ensure-rope (getf snap :rope)))
                 ((getf snap :text) (sy:rope (getf snap :text)))
                 (t (sy:rope ""))))
         (len (%rope-length rope))
         (pos (max 0 (min (or (getf snap :cursor-pos) 0) len)))
         (anchor (getf snap :selection-anchor)))
    (setf (buffer-rope buffer) rope
          (buffer-cursor-pos buffer) pos
          (buffer-goal-col buffer) (getf snap :goal-col)
          (buffer-selection-anchor buffer) (and anchor (max 0 (min anchor len)))
          (buffer-modified-p buffer) (not (null (getf snap :modified-p))))
    (setf (%buffer-coalescing-p buffer) nil
          (%buffer-last-insert-pos buffer) nil)))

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
      (sy:rope-string (%rope-subseq (buffer-rope buffer) start end)))))

(defun %splice-buffer (buffer start end insert-str &key (record-undo-p t))
  (let* ((rope (%ensure-rope (buffer-rope buffer)))
         (len (%rope-length rope))
         (s (max 0 (min start len)))
         (e (max s (min end len)))
         (ins (or insert-str ""))
         (changed-p (or (< s e) (plusp (length ins)))))
    (when changed-p
      (when record-undo-p
        (if (and (= s e) (= (length ins) 1))
            (%push-undo-coalescing buffer s e 1)
            (progn
              (%push-undo buffer)
              (setf (%buffer-coalescing-p buffer) nil
                    (%buffer-last-insert-pos buffer) nil))))
      (setf (buffer-rope buffer) (%rope-splice rope s e ins)
            (buffer-cursor-pos buffer) (+ s (length ins))
            (buffer-goal-col buffer) nil
            (buffer-selection-anchor buffer) nil
            (buffer-modified-p buffer) t)
      t)))

(defun buffer-set-text (buffer text &key file-path (mark-modified-p nil))
  (let ((str (if (stringp text) (%normalize-newlines text) "")))
    (setf (buffer-rope buffer) (sy:rope str)
          (buffer-cursor-pos buffer) 0
          (buffer-goal-col buffer) nil
          (buffer-selection-anchor buffer) nil
          (buffer-undo-stack buffer) '()
          (buffer-redo-stack buffer) '()
          (buffer-modified-p buffer) (not (null mark-modified-p))
          (%buffer-coalescing-p buffer) nil
          (%buffer-last-insert-pos buffer) nil)
    (when file-path
      (setf (buffer-file-path buffer) file-path))
    buffer))

(defun buffer-clear (buffer)
  (buffer-set-text buffer "" :mark-modified-p nil))

(defun buffer-insert (buffer text)
  (when (and (stringp text) (plusp (length text)))
    (let ((normalized (%normalize-newlines text)))
      (multiple-value-bind (sel-s sel-e) (buffer-selection-range buffer)
        (if sel-s
            (%splice-buffer buffer sel-s sel-e normalized)
            (let ((pos (%clamp-pos buffer (buffer-cursor-pos buffer))))
              (%splice-buffer buffer pos pos normalized)))))))

(defun buffer-delete-range (buffer start end)
  (%splice-buffer buffer start end ""))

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

(defun buffer-mark-saved (buffer)
  "Record that BUFFER's current text is on disk.
Every undo and redo state now differs from the file, so mark them modified."
  (flet ((dirty (snap)
           (let ((copy (copy-list snap)))
             (setf (getf copy :modified-p) t)
             copy)))
    (setf (buffer-undo-stack buffer) (mapcar #'dirty (buffer-undo-stack buffer))
          (buffer-redo-stack buffer) (mapcar #'dirty (buffer-redo-stack buffer))
          (buffer-modified-p buffer) nil
          (%buffer-coalescing-p buffer) nil
          (%buffer-last-insert-pos buffer) nil)))
