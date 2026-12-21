(defpackage #:basic-editor-morph-test
  (:use #:cl #:fiveam #:basic-editor-morph)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:mc #:morphenator-core))
  (:export #:basic-editor-morph-suite #:run-suite))

(in-package #:basic-editor-morph-test)

(def-suite basic-editor-morph-suite
  :description "Test suite for basic-editor-morph.")

(defun run-suite ()
  (let ((results (run 'basic-editor-morph-suite)))
    (explain! results)
    (results-status results)))
