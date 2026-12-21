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
