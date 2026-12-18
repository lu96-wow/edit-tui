#lang racket

;;; edit-tui/core/model/error.rkt —— core 错误记录纯状态
;;;
;;; error-record = (list 'error time severity source owner context message)
;;; 最新在前；上限 500。错误属于 core 全局状态独立 slice，不放在 session 内。

(provide max-error-records
         errors-add
         errors-clear
         errors-record?
         error-record-time
         error-record-severity
         error-record-source
         error-record-owner
         error-record-context
         error-record-message)

(define max-error-records 500)

(define (errors-record? e)
  (and (list? e) (= (length e) 7) (eq? (car e) 'error)))

(define (error-record-time e) (list-ref e 1))
(define (error-record-severity e) (list-ref e 2))
(define (error-record-source e) (list-ref e 3))
(define (error-record-owner e) (list-ref e 4))
(define (error-record-context e) (list-ref e 5))
(define (error-record-message e) (list-ref e 6))

(define (errors-add errors severity source owner context message
                    #:time [time 0])
  (define message*
    (if (and (string? message) (string=? message ""))
        "(no message)"
        (format "~a" message)))
  (define e (list 'error time severity source owner context message*))
  (define errs (cons e errors))
  (if (> (length errs) max-error-records)
      (take errs max-error-records)
      errs))

(define (errors-clear errors)
  (if (null? errors) errors '()))
