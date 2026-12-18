#lang racket

;;; edit-tui/core/event.rkt —— core event 纯数据协议
;;;
;;; 规范 event 形状：
;;;   (key tok) | (paste bytes) | (resize cols rows) | (quit)
;;;   (mouse token row col)
;;;   (timer id)
;;;   (job-result id kind result tag)
;;;   (io-result req ok? data)
;;;   (face-result did version token mode rows)
;;;
;;; shell 把设备 / worker / timer 结果归一化成上述 S-expr 后交给 step。

(provide event?
         event-kind
         event-args
         key-event paste-event resize-event quit-event mouse-event
         timer-event job-result-event io-result-event face-result-event)

(define (event? x)
  (and (pair? x) (symbol? (car x))))

(define event-kind car)
(define event-args cdr)

(define (key-event tok) (list 'key tok))
(define (paste-event bytes) (list 'paste bytes))
(define (resize-event cols rows) (list 'resize cols rows))
(define (quit-event) '(quit))
(define (mouse-event token row col) (list 'mouse token row col))
(define (timer-event id) (list 'timer id))
(define (job-result-event id kind result tag)
  (list 'job-result id kind result tag))
(define (io-result-event req ok? data)
  (list 'io-result req ok? data))
(define (face-result-event did version token mode rows)
  (list 'face-result did version token mode rows))
