#lang racket

;;; edit-tui/focus/model.rkt —— 焦点导航（纯）
;;;
;;; 规则：
;;;   · 只在 visible + focusable 的 pane 里走；
;;;   · 方向导航复用 core render panel 的 panel-neighbor（几何最近）；
;;;   · 鼠标命中：先找覆盖点的 pane，再检查 focusable；
;;;   · hidden pane 不在 layout-solve 的 rects 里，自然不参与。

(provide layout-pane-focusable?
         layout-focusable-panes
         layout-focus-pane-at
         layout-focus-neighbor)

(require (prefix-in l: "../layout/tree.rkt")
         (prefix-in l: "../layout/solve.rkt")
         (prefix-in p: "../pane/model.rkt")
         "../layout/config.rkt"
         "../projection/geometry.rkt"
         (prefix-in r: "../../../rebuild/core/api/panel.rkt"))

(define (layout-pane-focusable? layout config id)
  (define p (l:layout-pane layout id))
  (and p
       (p:pane-visible? p)
       (config-pane-focusable? config (p:pane-kind p))))

;; 方向导航用的 core render panel：view = pane-id，只保留可聚焦的 layout pane。
(define (layout-focusable-panes layout area config)
  (for/list ([p (in-list (layout->hit-panels layout area))]
             #:when (layout-pane-focusable? layout config (r:panel-view p)))
    p))

;; 鼠标坐标 → 可聚焦 pane-id | #f
(define (layout-focus-pane-at layout area config row col)
  (define id (l:layout-pane-id-at layout area row col))
  (and id (layout-pane-focusable? layout config id) id))

;; 方向导航：left / right / up / down → pane-id | #f
(define (layout-focus-neighbor layout area config from-id dir)
  (define panes (layout-focusable-panes layout area config))
  (define from
    (for/first ([p (in-list panes)]
                #:when (equal? (r:panel-view p) from-id))
      p))
  (define nbr (and from (r:panel-neighbor panes from dir)))
  (and nbr (r:panel-view nbr)))
