#lang racket

;;; rebuild/edit-tui/host/effects.rkt —— effect 解释器 + headless 驱动（唯一 impure 边界）

(require racket/file
         racket/path
         racket/string
         "../core/job/api.rkt"
         "../model/program.rkt"
         "../ops/step.rkt")

(provide run-effect run-effects run-headless)

(define (io-result req ok? data)
  (list 'io-result req ok? data))

(define (run-effect e registry)
  ;; -> (listof event)
  (cond
    [(not (pair? e)) '()]
    [(eq? (car e) 'effect)
     (define kind (cadr e))
     (define args (cddr e))
     (case kind
       [(fs/read)
        (match-define (list req path) args)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (list (io-result req #t (file->string path))))]
       [(fs/write)
        (match-define (list req path text) args)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (display-to-file text path #:exists 'truncate)
          (list (io-result req #t #t)))]
       [(job/submit)
        (match-define (list id job-kind payload tag) args)
        (define j (job id job-kind payload tag))
        (define result
          (with-handlers ([exn:fail? (lambda (ex) (job-error (exn-message ex)))])
            (run-service registry j)))
        (list (list 'job-result id job-kind result tag))]
       [(timer/schedule timer/cancel) '()]
       [else '()])]
    [else '()]))

(define (run-effects effects registry)
  (append* (for/list ([e (in-list effects)]) (run-effect e registry))))

;; 同步 headless 驱动：step -> 执行 effects -> 结果作为 events 继续。
(define (run-headless program world events #:max-steps [max-steps 1000])
  (define caps (make-caps program))
  (define registry (program-service-registry program))
  (let loop ([w world] [queue events] [n 0])
    (cond
      [(or (null? queue) (>= n max-steps)) w]
      [else
       (define ev (car queue))
       (define-values (w1 fx) (step caps w ev))
       (define next (run-effects fx registry))
       (loop w1 (append (cdr queue) next) (add1 n))])))
