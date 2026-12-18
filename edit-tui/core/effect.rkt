#lang racket

;;; edit-tui/core/effect.rkt —— core effect 纯数据协议
;;;
;;; effect = (effect kind arg ...)
;;; shell 只解释 effect；世界状态 / 插件状态不保存闭包。
;;; 常用 kind：fs/read fs/write fs/mkdir fs/rename fs/delete
;;;            job/submit timer/schedule timer/cancel face/compute
;;;            tui/write-bytes persist/write ...

(provide effect effect? effect-kind effect-args)

(define (effect kind . args)
  (cons 'effect (cons kind args)))

(define (effect? x)
  (and (pair? x) (eq? (car x) 'effect)))

(define (effect-kind x)
  (and (effect? x) (pair? (cdr x)) (cadr x)))

(define (effect-args x)
  (and (effect? x) (pair? (cdr x)) (cddr x)))
