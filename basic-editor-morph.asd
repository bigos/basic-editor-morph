(defsystem "basic-editor-morph"
  :version "0.1.0"
  :author "Jacek Podkanski <https://github.com/bigos>"
  :license "Unlicense"
  :description "Multi-line embeddable text editor morph built on basic-morphenator."
  :depends-on (#:morphenator-core
               #:basic-morphenator
               #:sycamore
               #:defclass-std)
  :pathname "src/"
  :serial t
  :components ((:file "packages")
               (:file "host-protocol")
               (:file "buffer")
               (:file "layout")
               (:file "search")
               (:file "editor-morph")
               (:file "file-io")
               (:file "events")
               (:file "rendering"))
  :in-order-to ((test-op (test-op "basic-editor-morph/tests"))))

(defsystem "basic-editor-morph/tests"
  :description "Tests for basic-editor-morph"
  :depends-on (#:basic-editor-morph
               #:basic-editor-morph/gtk4
               #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:module "editor_example_texts"
                :components ((:static-file "few-pages-with-long-lines.txt")))
               (:file "test-packages")
               (:file "host-protocol-tests")
               (:file "buffer-tests")
               (:file "layout-search-tests")
               (:file "morph-event-tests")
               (:file "scroll-tests")
               (:file "snapshot-tests"))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run!
                                       (uiop:find-symbol*
                                        :basic-editor-morph-suite
                                        :basic-editor-morph-test))
               (error "basic-editor-morph tests failed"))))

(defsystem "basic-editor-morph/app"
  :description "Standalone application entry point for basic-editor-morph."
  :depends-on (#:basic-editor-morph)
  :pathname "src/"
  :serial t
  :components ((:file "gtk-host")
               (:file "main")))

(defsystem "basic-editor-morph/gtk4"
  :description "GTK4/Cairo display-host adapter for basic-editor-morph."
  :depends-on (#:basic-editor-morph
               #:basic-editor-morph/app
               #:cl-cairo2
               #:cl-gtk4
               #:cl-gdk4)
  :pathname "src/"
  :serial t
  :components ((:file "gtk-host-gtk4")))

(defsystem "basic-editor-morph/gtk4-app"
  :description "Standalone GTK4 executable for basic-editor-morph."
  :depends-on (#:basic-editor-morph/app
               #:basic-editor-morph/gtk4)
  :build-operation "program-op"
  :build-pathname "build/basic-editor-morph"
  :entry-point "basic-editor-morph-app:main")

#|
(ql:quickload :basic-editor-morph/gtk4-app)
(in-package #:basic-editor-morph-app)
(main)
|#
