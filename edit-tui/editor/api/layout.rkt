#lang racket

;;; edit-tui/editor/api/layout.rkt —— 布局操作面 + 查询
;;;
;;; 不导出 layout-context / mouse / engine。

(require "../layout.rkt")

(provide editor-focus-pane-id
         editor-focus-pane
         editor-focus-pane-kind
         editor-focus-view-id
         editor-focus-view-if-attached!
         editor-focus-content-rect
         editor-visible-editor-panes
         editor-split!
         editor-close!
         editor-focus!
         editor-resize!
         editor-cycle-editor-view!
         editor-toggle-pane!
         editor-pane-visible?)
