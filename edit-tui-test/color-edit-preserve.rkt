#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/plugins/racket-color.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/face/api.rkt")

;; 文本编辑必须保留未改字符的 face：只让新插入字符暂时为默认 face，
;; 不能把整行 face 清空（否则异步着色回来前整行会闪一下）。
(define-values (p w0)
  (bootstrap #:initial-text "#lang racket\n(define foo foo)\n"
             #:initial-name "main.rkt"
             #:initial-path "/tmp/color-edit-preserve.rkt"
             #:plugins (list racket-color-plugin)
             #:async? #t
             #:screen (rect 0 0 80 24)))
(define caps (make-caps p))
(define registry (program-service-registry p))

(define (run-fx->events fx)
  (append* (for/list ([e (in-list fx)])
             (run-effect e registry))))

;; 初始 world：先完成一次异步着色，装好整轨 face。
(define-values (w1 fx1) (step caps w0 (list 'resize 80 24)))
(define ev1s (run-fx->events fx1))
(check-true (pair? ev1s))
(define w2
  (for/fold ([w w1]) ([ev (in-list ev1s)])
    (define-values (w* _fx) (step caps w ev))
    w*))
(define face-before (q-view-face-at w2 editor-vid 1 2))
(check-true (face? face-before))

;; 在行内插入一个字符：插入点新格默认；其后的旧字符 face 必须保留。
(define-values (wp _fp) (surface-set-point! caps w2 editor-vid 1 2))
(define-values (w3 fx3) (surface-insert! caps wp editor-vid "X"))
(define doc-line (q-view-text w3 editor-vid))
(check-equal? (list-ref (string-split doc-line "\n" #:trim? #f) 1)
              "(dXefine foo foo)")
;; 插入前后的旧字符仍有 syntax face。
(check-equal? (q-view-face-at w3 editor-vid 1 1) face-before)
(check-true (face? (q-view-face-at w3 editor-vid 1 3)))
;; 新插入字符暂时是默认 face，但整行没有被清空。
(check-false (q-view-face-at w3 editor-vid 1 2))
;; 异步 face 结果回来后新字符也会着色。
(define ev3s (run-fx->events fx3))
(define w4
  (for/fold ([w w3]) ([ev (in-list ev3s)])
    (define-values (w* _fx) (step caps w ev))
    w*))
(check-true (face? (q-view-face-at w4 editor-vid 1 2)))

(displayln "edit-tui-test/color-edit-preserve.rkt: ok")
