#lang racket

;;; edit-tui/editor/api/resource.rkt —— 已打开资源只读查询 + mode
;;;
;;; resource 变更入口只在 editor/host-api.rkt；这里只读。

(require "../resource.rkt"
         "../mode.rkt"
         "../context.rkt"
         "../state.rkt"
         "../engine/read.rkt")

(provide resource? resource-id resource-doc-id resource-path resource-name
         resource-mode resource-saved-version
         resources? resources-list resources-find-path
         resources-find-doc resources-opened-paths
         resource-dirty? resource-normalize-path resource-display-path
         editor-resource-for-view
         (all-from-out "../mode.rkt"))

;; view 成员关系归 engine：先由 view 找 doc-id，再由 doc-id 找 resource。
(define (editor-resource-for-view ed state vid)
  (define did (and vid (engine-view-doc-id (editor-engine ed) vid)))
  (and did (resources-find-doc (state-resources state) did)))
