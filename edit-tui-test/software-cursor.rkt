#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/render/bridge.rkt"
         "../edit-tui/render/paint.rkt"
         "../edit-tui/host/render.rkt"
         "../edit-tui/core/api.rkt"
         (prefix-in br: "../core/api/render.rkt"))

(install-default-theme!)

(define (cursor-draws ops)
  (for/list ([op (in-list ops)]
             #:when
             (and (eq? (car op) 'draw)
                  (let ([attr (list-ref op 4)])
                    (and (pair? attr) (eq? (car attr) 'cursor)))))
    op))

(define (draw-for-text ops text)
  (for/first ([op (in-list ops)]
              #:when (and (eq? (car op) 'draw)
                          (equal? (list-ref op 3) text)))
    op))

(define-values (program w0)
  (bootstrap #:initial-text "abc"
             #:initial-name "a.txt"
             #:screen (rect 0 0 60 20)))
(define caps (make-caps program))

;; 冷启动：软件光标为 reverse 格；不输出终端光标 show。
(define-values (rs1 render1 selection1 screen1 cold1)
  (world->render-frame w0 empty-render-state))
(check-true cold1)
(define ops1 (frame->paint-ops render1 selection1 screen1 #:clear? cold1))
(define cds1 (cursor-draws ops1))
(check-equal? (length cds1) 1)
(check-equal? (list-ref (car cds1) 3) "a")
;; 终端硬件光标必须被移到虚拟光标格（即使保持隐藏），供中文输入法定位。
(define cur1 (br:screen-primary-cursor screen1))
(check-true (and cur1 #t))
(check-true
 (and (member (list 'cursor-move (br:cursor-row cur1) (br:cursor-column cur1)) ops1) #t))
(define bytes1 (paint-ops->tui-bytes ops1))
(check-true (regexp-match? #rx"\u001b\\[7m" bytes1))
(check-false (regexp-match? #rx"\u001b\\[\\?25h" bytes1))

;; 光标右移：旧格恢复普通绘制，新格出现软件光标；仍无硬件 show。
(define-values (w1 _) (step caps w0 (list 'key (key 'right))))
(define-values (rs2 render2 selection2 screen2 cold2)
  (world->render-frame w1 rs1))
(check-false cold2)
(define ops2 (frame->paint-ops render2 selection2 screen2 #:clear? cold2))
(define cds2 (cursor-draws ops2))
(check-equal? (length cds2) 1)
(check-equal? (list-ref (car cds2) 3) "b")
(check-true (and (draw-for-text ops2 "a") #t))
(check-false
 (let ([a-op (draw-for-text ops2 "a")])
   (and (pair? (list-ref a-op 4)) (eq? (car (list-ref a-op 4)) 'cursor))))
(define bytes2 (paint-ops->tui-bytes ops2))
(check-true (regexp-match? #rx"\u001b\\[7m" bytes2))
(check-false (regexp-match? #rx"\u001b\\[\\?25h" bytes2))

;; 宽字符格也能作为软件光标绘制。
(define-values (program2 w2)
  (bootstrap #:initial-text "中a"
             #:initial-name "w.txt"
             #:screen (rect 0 0 60 20)))
(define-values (rs3 render3 selection3 screen3 cold3)
  (world->render-frame w2 empty-render-state))
(define ops3 (frame->paint-ops render3 selection3 screen3 #:clear? cold3))
(define cds3 (cursor-draws ops3))
(check-equal? (length cds3) 1)
(check-equal? (list-ref (car cds3) 3) "中")
