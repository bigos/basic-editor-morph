(in-package #:basic-editor-morph)

(defclass/std editor-search-state ()
  ((query :std "" :type string :accessor search-query)
   (origin :std 0 :type integer :accessor search-origin)
   (last-match :std nil :type (or null integer) :accessor search-last-match)
   (active-p :std nil :type boolean :accessor search-active-p)))

(defun make-editor-search-state ()
  (make-instance 'editor-search-state))

(defun search-begin (state &optional (origin 0))
  (setf (search-query state) ""
        (search-origin state) (max 0 origin)
        (search-last-match state) nil
        (search-active-p state) t)
  state)

(defun search-end (state)
  (setf (search-active-p state) nil)
  state)

(defun search-append (state text)
  (when (and (stringp text) (plusp (length text)))
    (setf (search-query state) (concatenate 'string (search-query state) text)
          (search-last-match state) nil
          (search-active-p state) t))
  (search-query state))

(defun search-backspace (state)
  (let ((q (search-query state)))
    (when (plusp (length q))
      (setf (search-query state) (subseq q 0 (1- (length q)))
            (search-last-match state) nil)))
  (search-query state))

(defun %find-next (text query start)
  (let ((len (length text))
        (qlen (length query)))
    (when (and (plusp qlen) (<= qlen len))
      (let* ((s (max 0 (min start len)))
             (hit (search query text :start2 s)))
        (or hit
            (when (plusp s)
              (search query text :start2 0)))))))

(defun %find-prev (text query before)
  (let ((len (length text))
        (qlen (length query)))
    (when (and (plusp qlen) (<= qlen len))
      (let* ((clamped-before (max 0 (min before len)))
             (limit (min (- len qlen) (1- clamped-before)))
             (hit (and (>= limit 0)
                       (search query text :end2 (+ limit qlen) :from-end t))))
        (or hit
            (when (< clamped-before len)
              (search query text :from-end t)))))))

(defun search-next (state buffer)
  "Select the next match of STATE's query in BUFFER (wrapping). Returns match start or NIL."
  (let* ((query (search-query state))
         (text (buffer-string buffer))
         (last (search-last-match state))
         (start (if last
                    (min (length text) (1+ last))
                    (max 0 (min (or (buffer-cursor-pos buffer) 0) (length text)))))
         (pos (%find-next text query start)))
    (when pos
      (setf (search-last-match state) pos
            (buffer-selection-anchor buffer) pos
            (buffer-cursor-pos buffer) (+ pos (length query))
            (buffer-goal-col buffer) nil)
      pos)))

(defun search-prev (state buffer)
  "Select the previous match of STATE's query in BUFFER (wrapping). Returns match start or NIL."
  (let* ((query (search-query state))
         (text (buffer-string buffer))
         (before (or (search-last-match state)
                     (buffer-cursor-pos buffer)
                     0))
         (pos (%find-prev text query before)))
    (when pos
      (setf (search-last-match state) pos
            (buffer-selection-anchor buffer) pos
            (buffer-cursor-pos buffer) (+ pos (length query))
            (buffer-goal-col buffer) nil)
      pos)))
