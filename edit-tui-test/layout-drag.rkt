#lang racket

;; seam 拖动：单条缝只改对应轴；两条缝交点（角点）同时改两条轴。
(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/frame.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/layout/api.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../core/api/value.rkt"
         "../edit-tui/config/layout.rkt")

(define-values (program w0)
  (bootstrap #:initial-text "#lang racket\n(define x 1)\n"
             #:initial-name "main.rkt"
             #:initial-path "/tmp/edit-layout-drag-main.rkt"
             #:plugins '()
             #:screen (rect 0 0 80 24)))
(define caps (make-caps program))
(define area (q-screen w0))
(define (pane-rect w id) (hash-ref (layout-pane-rects (q-layout w) area) id))

;; 默认布局：sidebar(24) | [editor(18) / docs(5)] / status(1)。
;; root 竖缝在 col 23/24；status 上横缝在 row 22/23，两者交于 (23,24)。
(let ()
  (define-values (w1 _fx1) (step caps w0 (list 'mouse 'press 23 24)))
  (define-values (w2 _fx2) (step caps w1 (list 'mouse 'move 20 20)))
  (check-equal? (rect-w (pane-rect w2 'sidebar)) 20)
  (check-equal? (rect-h (pane-rect w2 'status)) 4)
  (check-equal? (rect-x (pane-rect w2 'editor)) 20)
  (check-equal? (rect-y (pane-rect w2 'status)) 20))

;; 只按在竖缝非交点处：横向拖动只改 sidebar 宽度，不碰 status 高度。
(let ()
  (define-values (w1 _fx1) (step caps w0 (list 'mouse 'press 9 23)))
  (define-values (w2 _fx2) (step caps w1 (list 'mouse 'move 9 30)))
  (check-equal? (rect-w (pane-rect w2 'sidebar)) 31)
  (check-equal? (rect-h (pane-rect w2 'status)) 1))

(displayln "edit-tui-test/layout-drag.rkt: ok")
