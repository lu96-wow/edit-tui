#lang racket

;;; edit-tui/api/display.rkt —— core 显示资源操作面
;;;
;;; 插件通过 (owner, key) 幂等创建/定位自己的显示资源；
;;; 内容写入围绕 display-id，挂载 view 由布局/core 管理。
;;;
;;; 只读查询在 api/query.rkt：q-display-*。

(require "../core/ops/display.rkt"
         "../core/model/display.rkt")

(provide display-open!
         display-ensure!
         display-close!
         display-write!
         display-write-lines!
         display-set-cursor!
         display-set-readonly!
         display-attach-view!
         display-resource?
         display-resource-id
         display-resource-owner
         display-resource-key
         display-resource-name
         display-resource-role
         display-resource-policy
         display-resource-doc-id
         display-resource-view-id)
