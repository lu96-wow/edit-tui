#lang racket

;;; edit-tui/host/close.rkt —— editor tab 切换 / 关闭 buffer
;;;
;;; 关闭 buffer = 从所有 layout pane 摘掉它的 views，删 engine doc，删 resource。
;;; 关闭 pane（C-w d）仍然只摘 pane，view / resource 保留，之后可 placement。

(require "layout.rkt"
         "bilingual.rkt"
         "../editor/engine/read.rkt"
         "../editor/engine/lifecycle.rkt"
         "../editor/context.rkt"
         "../editor/state.rkt"
         "../editor/resource.rkt"
         "../editor/layout.rkt"
         "../features/input/api.rkt")

(provide editor-close-buffer-command
         editor-close-buffer-resource-command
         editor-close-resource!)

(define (editor-close-resource! ed state rid)
  (define r (resources-find-doc (state-resources state) rid))
  (cond
    [(not r) (values state '())]
    [else
     ;; 源 view 还在时先清理 pair：这样 source pane face 能恢复。
     (define-values (state-pair actions-pair)
       (bilingual-close-pair-for-source! ed state (resource-doc-id r)))
     (define views (or (engine-view-ids-for-doc (editor-engine ed) (resource-doc-id r)) '()))
     (define state0
       (for/fold ([s state-pair]) ([vid (in-list views)])
         (editor-detach-view! s vid)))
     (engine-remove-doc! (editor-engine ed) (resource-doc-id r))
     (define state*
       (state-with-flash
        (state-with-resources state0
                              (resources-remove (state-resources state0) rid))
        (format "closed: ~a" (or (resource-path r) (resource-name r)))))
     (values state* actions-pair)]))

;; 按 resource id 关闭：dirty -> close-confirm；clean -> 直接关闭。
(define (editor-close-buffer-resource-command ed state rid)
  (define r (resources-find-doc (state-resources state) rid))
  (cond
    [(not r) (values (state-with-flash state "close: no resource") '())]
    [(resource-dirty? r (engine-doc-version (editor-engine ed) (resource-doc-id r)))
     (values (editor-input-open state 'close-confirm
                                (format "Close ~a? (y/n) "
                                        (or (resource-path r) (resource-name r)))
                                (list 'close rid))
             '())]
    [else (editor-close-resource! ed state rid)]))

;; 关闭当前 focus resource。
(define (editor-close-buffer-command ed state)
  (define vid (editor-focus-view-id state))
  (define did (and vid (engine-view-doc-id (editor-engine ed) vid)))
  (define r (and did (state-resource-for-doc state did)))
  (cond
    [(not r) (values (state-with-flash state "close: no resource") '())]
    [else (editor-close-buffer-resource-command ed state (resource-id r))]))
