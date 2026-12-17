#lang racket

;;; rebuild/edit-tui/host/effects.rkt —— 同步 effect 解释器 + headless 驱动
;;;
;;; 交互式 shell 使用 host/runtime.rkt 的异步 worker；
;;; 这里保留同一 effect/event 协议的同步执行版本，用于 headless 脚本与确定性测试。
;;; IO 可注入 mock（#:io-read / #:io-write）；默认使用真实文件 IO。

(require racket/file
         racket/match
         racket/path
         racket/string
         "../core/job/api.rkt"
         "../model/program.rkt"
         "../ops/step.rkt")

(provide io-result
         run-effect
         run-effects
         run-headless)

(define (io-result req ok? data)
  (list 'io-result req ok? data))

(define (default-io-write path text)
  (display-to-file text path #:exists 'truncate)
  #t)

;; -> (listof event)
(define (run-effect e registry
                    #:io-read [io-read file->string]
                    #:io-write [io-write default-io-write])
  (cond
    [(not (and (pair? e) (eq? (car e) 'effect))) '()]
    [else
     (match e
       [(list 'effect 'fs/read req path)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (list (io-result req #t (io-read path))))]
       [(list 'effect 'fs/write req path text)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (io-write path text)
          (list (io-result req #t #t)))]
       [(list 'effect 'fs/mkdir req path)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (make-directory* (if (path? path) path (string->path path)))
          (list (io-result req #t #t)))]
       [(list 'effect 'fs/rename req from to)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (rename-file-or-directory
           (if (path? from) from (string->path from))
           (if (path? to) to (string->path to))
           #f)
          (list (io-result req #t #t)))]
       [(list 'effect 'fs/delete req path kind)
        (with-handlers ([exn:fail? (lambda (ex) (list (io-result req #f (exn-message ex))))])
          (define p (if (path? path) path (string->path path)))
          (cond
            [(directory-exists? p) (delete-directory/files p)]
            [(file-exists? p) (delete-file p)]
            [(link-exists? p) (delete-file p)]
            [else (void)])
          (list (io-result req #t #t)))]
       [(list 'effect 'job/submit id job-kind payload tag)
        (define j (job id job-kind payload tag))
        (define result
          (with-handlers ([exn:fail? (lambda (ex) (job-error (exn-message ex)))])
            (run-service registry j)))
        (list (list 'job-result id job-kind result tag))]
       [(list 'effect 'face/compute req did version service-kind payload)
        (define result
          (with-handlers ([exn:fail? (lambda (_) #f)])
            (run-service registry (job req service-kind payload #f))))
        (if result
            (list (list 'face-result did version result))
            '())]
       [(list 'effect 'timer/schedule _id _delay) '()]
       [(list 'effect 'timer/cancel _id) '()]
       [_ '()])]))

(define (run-effects effects registry
                     #:io-read [io-read file->string]
                     #:io-write [io-write default-io-write])
  (append* (for/list ([e (in-list effects)])
             (run-effect e registry #:io-read io-read #:io-write io-write))))

;; 同步 headless 驱动：step -> 同步执行 effects -> 结果作为 events 继续。
(define (run-headless program world events
                      #:max-steps [max-steps 1000]
                      #:io-read [io-read file->string]
                      #:io-write [io-write default-io-write])
  (define caps (make-caps program))
  (define registry (program-service-registry program))
  (let loop ([w world] [queue events] [n 0])
    (cond
      [(or (null? queue) (>= n max-steps)) w]
      [else
       (define ev (car queue))
       (define-values (w1 fx) (step caps w ev))
       (define next (run-effects fx registry #:io-read io-read #:io-write io-write))
       (loop w1 (append (cdr queue) next) (add1 n))])))
