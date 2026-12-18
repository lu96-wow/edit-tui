#lang racket

;;; edit-tui/api/resource.rkt —— core 文件资源管理能力面
;;;
;;; 同时导出已打开资源只读查询（含 resource-display-path：workspace root 内返回
;;; 相对路径、root 外返回绝对路径），与旧 editor/api/resource.rkt 的能力面对齐。

(require "../ops/resource.rkt"
         "../model/resource.rkt"
         "../model/mode.rkt"
         "../model/query.rkt")

(provide (all-from-out "../ops/resource.rkt"
                       "../model/resource.rkt"
                       "../model/mode.rkt")
         q-resource-for-doc
         q-resource-for-view)
