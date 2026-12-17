#lang racket

;;; edit-tui/pane/api.rkt —— pane 资源 API
;;;
;;; 只导出功能面；不导出内部构造细节之外的布局函数。

(require "model.rkt")

(provide
 ;; 类型判断 / 读
 pane?
 pane-id
 pane-kind
 pane-views
 pane-active
 pane-fixed-w
 pane-fixed-h
 pane-hidden?
 pane-restore
 pane-borders
 pane-face
 pane-weight
 pane-view
 pane-visible?

 ;; restore
 restore?
 restore-rect
 restore-parent-rect

 ;; 构造
 make-pane
 make-empty-editor-pane

 ;; 纯更新
 pane-set-views
 pane-set-active
 pane-set-fixed
 pane-set-face
 pane-set-hidden
 pane-set-restore)
