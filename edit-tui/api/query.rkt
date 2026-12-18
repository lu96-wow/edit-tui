#lang racket

;;; api/query.rkt —— world 只读查询（插件公开面）
;;;
;;; 只导出查询 / 纯读取访问器；不导出 doc/view/store 的构造、编辑或状态迁移函数。

(require "../core/model/query.rkt"
         "../core/model/coords.rkt"
         (only-in "../core/model/doc.rkt"
                  doc? doc-id doc-role doc-name
                  doc-lines doc-faces doc-text doc-line doc-line-length
                  doc-version doc-content-version doc-face-version doc-face-key
                  doc-readonly? doc-meta-ref doc-text-track text-track-lines
                  doc-face-track doc-history-enabled? doc-can-undo? doc-can-redo?
                  face-at)
         (only-in "../core/model/view.rkt"
                  view? view-id view-doc view-selections view-viewport
                  view-point view-point-line view-point-column view-primary-range
                  viewport? viewport-top-line viewport-left-column viewport-width
                  viewport-height viewport-mode viewport-line-numbers?)
         (only-in "../core/model/resource.rkt"
                  resource? resource-id resource-doc-id resource-path resource-name
                  resource-mode resource-command-stack resource-saved-version
                  resources? resources-list resources-find-path resources-find-doc
                  resources-find-id resources-opened-paths
                  resource-normalize-path resource-display-path resource-dirty?)
         (only-in "../core/model/frame.rkt"
                  area-slot? area-slot-parent-id area-slot-side
                  editor-area? editor-area-layout editor-area-focus
                  view-location? view-location-area-id view-location-pane-id))

(provide (all-from-out "../core/model/query.rkt")
         world-view-point->screen
         world-view-screen->point
         world-view-screen->point/nearest
         ;; pure doc/view/resource read surface
         doc? doc-id doc-role doc-name
         doc-lines doc-faces doc-text doc-line doc-line-length
         doc-version doc-content-version doc-face-version doc-face-key
         doc-readonly? doc-meta-ref doc-text-track text-track-lines
         doc-face-track doc-history-enabled? doc-can-undo? doc-can-redo?
         face-at
         view? view-id view-doc view-selections view-viewport
         view-point view-point-line view-point-column view-primary-range
         viewport? viewport-top-line viewport-left-column viewport-width
         viewport-height viewport-mode viewport-line-numbers?
         resource? resource-id resource-doc-id resource-path resource-name
         resource-mode resource-command-stack resource-saved-version
         resources? resources-list resources-find-path resources-find-doc
         resources-find-id resources-opened-paths
         resource-normalize-path resource-display-path resource-dirty?
         area-slot? area-slot-parent-id area-slot-side
         editor-area? editor-area-layout editor-area-focus
         view-location? view-location-area-id view-location-pane-id)
