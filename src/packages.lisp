(defpackage #:basic-editor-morph
  (:use #:cl)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:mc #:morphenator-core)
                    (#:sy #:sycamore))
  (:import-from #:defclass-std #:defclass/std)
  (:export

   ;; Host protocol
   #:editor-host-ops
   #:make-editor-host-ops
   #:make-headless-editor-host-ops
   #:host-confirm-discard
   #:host-quit
   #:host-clipboard-get
   #:host-clipboard-set
   #:host-open-dialog
   #:host-save-dialog
   #:host-about-dialog
   #:host-help-dialog
   #:host-steal-focus

   ;; File I/O
   #:%read-file-utf8
   #:%write-file-utf8
   #:%save-buffer-to-host
   #:%open-file-into-editor

   ;; Buffer & history
   #:editor-buffer
   #:make-editor-buffer
   #:buffer-string
   #:buffer-length
   #:buffer-cursor-pos
   #:buffer-goal-col
   #:buffer-selection-anchor
   #:buffer-selection-range
   #:buffer-selected-text
   #:buffer-modified-p
   #:buffer-file-path
   #:buffer-clear
   #:buffer-set-text
   #:buffer-insert
   #:buffer-delete-range
   #:buffer-delete-backward
   #:buffer-delete-forward
   #:buffer-select-all
   #:buffer-clear-selection
   #:buffer-undo
   #:buffer-redo
   #:buffer-mark-saved
   #:buffer-can-undo-p
   #:buffer-can-redo-p

   ;; Layout & visual rows
   #:visual-row
   #:visual-row-index
   #:visual-row-home
   #:visual-row-end
   #:visual-row-ends-with-newline-p
   #:visual-row-logical-line
   #:visual-row-logical-line-first-p
   #:editor-layout
   #:compute-editor-layout
   #:editor-layout-rows
   #:editor-layout-row-count
   #:editor-layout-max-col
   #:layout-row-at-index
   #:layout-row-for-pos
   #:pos-to-row-col
   #:row-col-to-pos
   #:point-to-pos

   ;; Search
   #:editor-search-state
   #:make-editor-search-state
   #:search-active-p
   #:search-query
   #:search-begin
   #:search-end
   #:search-append
   #:search-backspace
   #:search-next
   #:search-prev

   ;; Morph & protocol hooks
   #:basic-editor-morph
   #:editor-morph-buffer
   #:editor-morph-host-ops
   #:editor-morph-search
   #:editor-morph-wrap-mode
   #:editor-morph-wrap-column
   #:editor-morph-first-line
   #:editor-morph-first-col
   #:editor-morph-font-size
   #:editor-morph-read-only-p
   #:editor-morph-show-status-p
   #:editor-morph-dragging-p
   #:editor-morph-status-text
   #:on-editor-change
   #:on-editor-cursor-move
   #:on-editor-save
   #:on-editor-open

   ;; Event & cursor API
   #:editor-move-cursor-pos
   #:editor-move-left
   #:editor-move-right
   #:editor-move-up
   #:editor-move-down
   #:editor-move-home
   #:editor-move-end
   #:editor-move-doc-start
   #:editor-move-doc-end
   #:editor-toggle-wrap
   #:editor-copy
   #:editor-cut
   #:editor-paste
   #:editor-open
   #:editor-save
   #:editor-save-as
   #:editor-handle-key
   #:editor-handle-mouse-button
   #:editor-handle-mouse-motion
   #:editor-handle-scroll
   #:editor-handle-resize

   ;; Rendering
   #:render-editor-content
   #:editor-snapshot-png

   ;; Shortcut reference (F1 help)
   #:*editor-shortcuts*))
