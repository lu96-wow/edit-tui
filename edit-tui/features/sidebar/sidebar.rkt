#lang racket

;;; edit-tui/features/sidebar/sidebar.rkt —— sidebar chrome 操作
;;;
;;; sidebar 是 app/chrome 行为，不是通用 editor layout：
;;;   · 同一 sidebar pane 内切 tab
;;;   · 显 / 隐 sidebar（保持 fixed size / ratio + min clamp）

(require "../../core/layout/api.rkt"
         (prefix-in p: "../../core/pane/api.rkt")
         "../../editor/api/state.rkt"
         "../../editor/api/layout.rkt")

(provide editor-cycle-sidebar-view!
         editor-toggle-sidebar!)

(define (sidebar-pane-id state)
  (define l (state-layout state))
  (define focus (and l (layout-focus l)))
  (define fp (and focus (layout-pane l focus)))
  (cond
    [(and fp (eq? (p:pane-kind fp) 'sidebar)) focus]
    [l (for/first ([pid (in-list (layout-pane-ids l))]
                   #:when (eq? (p:pane-kind (layout-pane l pid)) 'sidebar))
         pid)]
    [else #f]))

(define (editor-cycle-sidebar-view! ed state)
  (define l (state-layout state))
  (define pid (sidebar-pane-id state))
  (cond
    [(not pid) (values (state-with-flash state "sidebar: no pane") '())]
    [else
     (define-values (l* ok?) (layout-pane-cycle-active-view l pid))
     (cond
       [ok? (values (state-with-layout state l*) '())]
       [else (values (state-with-flash state "sidebar: only one view") '())])]))

(define (editor-toggle-sidebar! ed state)
  (define pid (sidebar-pane-id state))
  (cond
    [(not pid) (values (state-with-flash state "sidebar: no pane") '())]
    ;; 显隐逻辑统一在 editor/layout.rkt 的 editor-toggle-pane!。
    [else (editor-toggle-pane! ed state pid)]))
