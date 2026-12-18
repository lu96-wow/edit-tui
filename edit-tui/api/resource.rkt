#lang racket

;;; edit-tui/api/resource.rkt —— 文件资源写操作 / 路径匹配能力面
;;;
;;; 只读资源访问器在 api/query.rkt（resource-* / resources-list / ...）。

(require (only-in "../core/ops/resource.rkt"
                  resource-path-within?
                  affected-resource-by-path?
                  close-resources-at-path!
                  rename-resources-at-path!)
         (only-in "../core/model/resource.rkt"
                  empty-resources
                  make-resource
                  resources-add
                  resources-remove
                  resources-set-saved-version
                  resources-set-path
                  resources-set-command-stack)
         (only-in "../core/model/mode.rkt"
                  doc-mode-for
                  mode-command-stack))

(provide resource-path-within?
         affected-resource-by-path?
         close-resources-at-path!
         rename-resources-at-path!
         empty-resources
         make-resource
         resources-add
         resources-remove
         resources-set-saved-version
         resources-set-path
         resources-set-command-stack
         doc-mode-for
         mode-command-stack)
