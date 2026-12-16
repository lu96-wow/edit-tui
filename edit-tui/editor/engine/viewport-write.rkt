#lang racket

;;; edit-tui/editor/engine/viewport-write.rkt —— 通用 viewport 写能力
;;;
;;; viewport 是 view 属性，不属于某个文档种类；行列同步只改视口锚点，
;;; 不改文本 / history / changes。

(require "../../../rebuild/core/api/view.rkt"
         "read.rkt")

(provide engine-set-view-anchor-point!
         engine-set-view-line-numbers!
         engine-toggle-view-line-numbers!)

(define (engine-set-view-anchor-point! e vid p)
  (define v (engine-view-object e vid))
  (when v
    (view-scroll-to-point! v p))
  (void))

(define (engine-set-view-line-numbers! e vid on?)
  (define v (engine-view-object e vid))
  (when (and v (not (equal? (and (view-line-numbers? v) #t) (and on? #t))))
    (view-toggle-line-numbers! v))
  (void))

(define (engine-toggle-view-line-numbers! e vid)
  (define v (engine-view-object e vid))
  (and v
       (let ([on? (not (view-line-numbers? v))])
         (view-toggle-line-numbers! v)
         on?)))
