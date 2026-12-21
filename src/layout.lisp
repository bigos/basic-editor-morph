(in-package #:basic-editor-morph)

(defstruct (visual-row
            (:constructor %make-visual-row
                (&key index home end ends-with-newline-p)))
  (index 0 :type integer)
  (home 0 :type integer)
  (end 0 :type integer)
  (ends-with-newline-p nil :type boolean))

(defstruct (editor-layout
            (:constructor %make-editor-layout
                (&key rows row-count max-col wrap-mode wrap-column)))
  (rows #() :type vector)
  (row-count 1 :type integer)
  (max-col 0 :type integer)
  (wrap-mode :wrap :type symbol)
  (wrap-column 80 :type integer))

(defun visual-row-content-length (row)
  (max 0 (- (visual-row-end row)
             (visual-row-home row)
             (if (visual-row-ends-with-newline-p row) 1 0))))

(defun compute-editor-layout (text &key (wrap-mode :wrap) (wrap-column 80))
  "Single-source visual row table for TEXT under :WRAP or :TRIM mode."
  (let* ((str (if (stringp text) text ""))
         (len (length str))
         (wrap-p (eq wrap-mode :wrap))
         (col-limit (max 1 (or wrap-column 80)))
         (rows '())
         (idx 0)
         (max-col 0)
         (pos 0))
    (flet ((emit (home end)
             (let* ((nl-p (and (< home end)
                               (<= end len)
                               (char= #\Newline (char str (1- end)))))
                    (content-len (max 0 (- end home (if nl-p 1 0))))
                    (row (%make-visual-row :index idx
                                          :home home
                                          :end end
                                          :ends-with-newline-p nl-p)))
               (push row rows)
               (setf max-col (max max-col content-len))
               (incf idx))))
      (if (zerop len)
          (emit 0 0)
          (progn
            (loop while (< pos len)
                  for nl = (position #\Newline str :start pos)
                  for line-end = (or nl len)
                  for row-end = (if nl (1+ nl) len)
                  for line-len = (- line-end pos)
                  do (cond
                       ((or (not wrap-p) (<= line-len col-limit))
                        (emit pos row-end))
                       (t
                        (let ((start pos))
                          (loop while (< start line-end)
                                for next-start = (+ start col-limit)
                                for last-p = (>= next-start line-end)
                                do (emit start (if last-p row-end next-start))
                                   (setf start next-start)))))
                  (setf pos row-end))
            (when (char= #\Newline (char str (1- len)))
              (emit len len)))))
    (%make-editor-layout :rows (coerce (nreverse rows) 'vector)
                         :row-count (max 1 idx)
                         :max-col max-col
                         :wrap-mode wrap-mode
                         :wrap-column col-limit)))

(defun layout-row-at-index (layout row-idx)
  (let* ((rows (editor-layout-rows layout))
         (n (length rows)))
    (when (plusp n)
      (aref rows (max 0 (min row-idx (1- n)))))))

(defun layout-row-for-pos (layout pos)
  "Return the visual row owning buffer offset POS."
  (let* ((rows (editor-layout-rows layout))
         (n (length rows))
         (p (max 0 pos)))
    (loop for i from 0 below n
          for row = (aref rows i)
          for next = (if (< (1+ i) n) (aref rows (1+ i)) nil)
          for home = (visual-row-home row)
          for end = (visual-row-end row)
          for content-end = (+ home (visual-row-content-length row))
          do (cond
               ((and next (< p (visual-row-home next)))
                (return row))
               ((and (null next) (<= home p end))
                (return row))
               ((and next (= p (visual-row-home next))
                     (visual-row-ends-with-newline-p row))
                (return next))
               ((<= home p content-end)
                (return row)))
          finally (return (aref rows (1- n))))))

(defun pos-to-row-col (layout pos)
  (let* ((row (layout-row-for-pos layout pos))
         (col (max 0 (min (- pos (visual-row-home row))
                          (visual-row-content-length row)))))
    (values (visual-row-index row) col)))

(defun row-col-to-pos (layout row-idx col)
  (let ((row (layout-row-at-index layout row-idx)))
    (if row
        (+ (visual-row-home row)
           (max 0 (min (max 0 col) (visual-row-content-length row))))
        0)))

(defun point-to-pos (layout local-x local-y
                     &key (first-line 0) (first-col 0)
                          (char-width 9) (line-height 20) (pad-x 6) (pad-y 4))
  "Map viewport-local (LOCAL-X, LOCAL-Y) to a buffer offset using LAYOUT."
  (let* ((row-offset (max 0 (floor (- local-y pad-y) (max 1 line-height))))
         (target-row (+ (max 0 first-line) row-offset))
         (col-offset (max 0 (round (- local-x pad-x) (max 1 char-width))))
         (target-col (+ (max 0 first-col) col-offset)))
    (row-col-to-pos layout target-row target-col)))
