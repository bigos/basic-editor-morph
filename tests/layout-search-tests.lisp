(in-package #:basic-editor-morph-test)

(in-suite basic-editor-morph-suite)

(test wrap-layout-and-search-wraparound
      (let* ((layout (compute-editor-layout (format nil "alpha~%abcdefghij~%alpha")
                                            :wrap-mode :wrap
                                            :wrap-column 5))
             (buf (make-editor-buffer :text "foo bar foo baz foo"))
             (st (make-editor-search-state)))
        (is (= 4 (editor-layout-row-count layout)))
        (search-begin st 0)
        (search-append st "foo")
        (is (= 0 (search-next st buf)))
        (is (= 8 (search-next st buf)))
        (is (= 16 (search-next st buf)))
        (is (= 0 (search-next st buf)))
        (is (= 16 (search-prev st buf)))))

(test search-overlap-and-prev-boundary
      ;; Overlapping matches: search-next advances by 1, so "aaa"/"aa" matches at 0 then 1.
      (let ((buf (make-editor-buffer :text "aaa"))
            (st (make-editor-search-state)))
        (search-begin st 0)
        (search-append st "aa")
        (is (= 0 (search-next st buf)))
        (is (= 1 (search-next st buf)))
        ;; Third call wraps back to 0.
        (is (= 0 (search-next st buf))))

      ;; search-prev from position 0 wraps to the last match.
      (let ((buf (make-editor-buffer :text "foo bar foo baz foo"))
            (st (make-editor-search-state)))
        (search-begin st 0)
        (search-append st "foo")
        (is (= 16 (search-prev st buf)))
        ;; From the last match, prev goes to the previous one.
        (is (= 8 (search-prev st buf)))
        (is (= 0 (search-prev st buf)))
        ;; From the first match, prev wraps to the last.
        (is (= 16 (search-prev st buf)))))
