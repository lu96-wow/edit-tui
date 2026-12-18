#lang racket

;;; edit-tui/host/runtime.rkt —— 异步 shell runtime（job / IO / timer）
;;;
;;; 纯 step 产出 effect；这里把 effect 分发给后台线程，结果作为 event 放进
;;; event-channel，由 TUI shell 的 on-source 再送回 step。
;;;
;;; 线程 / channel / 锁都只存在于 shell；不进入 world / 插件状态。

(require racket/async-channel
         racket/file
         racket/match
         "../core/job/api.rkt"
         "../core/model/program.rkt"
         "../core/model/pure-data.rkt")

(provide (struct-out runtime)
         start-runtime
         stop-runtime
         dispatch-effects!
         dispatch-effect!
         runtime-event-channel
         runtime-dispatched-count)

(struct runtime
  (event-channel
   services
   job-channel
   io-channel
   job-workers
   io-workers
   face-channel
   face-workers
   face-pending
   face-queued
   face-cache
   face-lock
   timers
   timer-lock
   dispatched
   dispatch-lock
   stopped?)
  #:mutable
  #:transparent)

;;; ════════════════ job workers ════════════════

(define (run-job-submit! rt id kind payload tag [snapshot #f])
  (define services (runtime-services rt))
  (define raw
    (with-handlers ([exn:fail? (lambda (ex) (job-error (exn-message ex)))])
      (run-service services (job id kind payload tag) snapshot)))
  (define result
    (if (pure-boundary-data? raw)
        raw
        (job-error (format "service ~a returned non-pure result (~a)"
                           kind (describe-boundary-data raw)))))
  (async-channel-put (runtime-event-channel rt)
                     (list 'job-result id kind result tag)))

(define (job-worker-loop rt)
  (let loop ()
    (define e (async-channel-get (runtime-job-channel rt)))
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (match e
        [(list 'effect 'job/submit id kind payload tag snapshot)
         (run-job-submit! rt id kind payload tag snapshot)]
        [(list 'effect 'job/submit id kind payload tag)
         (run-job-submit! rt id kind payload tag #f)]
        [_ (void)]))
    (loop)))

;;; ════════════════ IO workers ════════════════

(define (run-io-effect! rt e)
  (define result
    (match e
      [(list 'effect 'fs/read req path)
       (with-handlers ([exn:fail? (lambda (ex)
                                    (list 'io-result req #f (exn-message ex)))])
         (list 'io-result req #t (file->string path)))]
      [(list 'effect 'fs/write req path text)
       (with-handlers ([exn:fail? (lambda (ex)
                                    (list 'io-result req #f (exn-message ex)))])
         (display-to-file text path #:exists 'truncate)
         (list 'io-result req #t #t))]
      [(list 'effect 'fs/write req path text mode)
       (with-handlers ([exn:fail? (lambda (ex)
                                    (list 'io-result req #f (exn-message ex)))])
         (display-to-file text path
                          #:exists (if (eq? mode 'error) 'error 'truncate))
         (list 'io-result req #t #t))]
      [(list 'effect 'fs/mkdir req path)
       (with-handlers ([exn:fail? (lambda (ex)
                                    (list 'io-result req #f (exn-message ex)))])
         (make-directory* (if (path? path) path (string->path path)))
         (list 'io-result req #t #t))]
      [(list 'effect 'fs/rename req from to)
       (with-handlers ([exn:fail? (lambda (ex)
                                    (list 'io-result req #f (exn-message ex)))])
         (rename-file-or-directory
          (if (path? from) from (string->path from))
          (if (path? to) to (string->path to))
          #f)
         (list 'io-result req #t #t))]
      [(list 'effect 'fs/delete req path kind)
       (with-handlers ([exn:fail? (lambda (ex)
                                    (list 'io-result req #f (exn-message ex)))])
         (define p (if (path? path) path (string->path path)))
         (cond
           [(directory-exists? p) (delete-directory/files p)]
           [(file-exists? p) (delete-file p)]
           [(link-exists? p) (delete-file p)]
           [else (void)])
         (list 'io-result req #t #t))]
      [_ #f]))
  (when result
    (async-channel-put (runtime-event-channel rt) result)))

(define (io-worker-loop rt)
  (let loop ()
    (define e (async-channel-get (runtime-io-channel rt)))
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (run-io-effect! rt e))
    (loop)))

;;; ════════════════ face workers ════════════════

(define (parse-face-result raw)
  ;; face service 协议：(list token mode rows new-cache)。
  (and (pair? raw)
       (pair? (cdr raw))
       (pair? (cddr raw))
       (pair? (cdddr raw))
       (let ([token (car raw)]
             [mode (cadr raw)]
             [rows (caddr raw)]
             [new-cache (cadddr raw)])
         (and (memq mode '(full delta))
              (pure-boundary-data? token)
              (pure-boundary-data? rows)
              (list token mode rows new-cache)))))

(define (handle-face-compute! rt req did version service-kind payload snapshot)
  (define key (cons service-kind did))
  (define cached (hash-ref (runtime-face-cache rt) key #f))
  (define raw
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (run-service (runtime-services rt)
                   (job req service-kind (list cached payload) #f)
                   snapshot)))
  (define parsed (parse-face-result raw))
  (when parsed
    (define-values (token mode rows new-cache) (apply values parsed))
    (hash-set! (runtime-face-cache rt) key new-cache)
    (async-channel-put (runtime-event-channel rt)
                       (list 'face-result did version token mode rows))))

(define (face-worker-loop rt)
  (let loop ()
    (define did (async-channel-get (runtime-face-channel rt)))
    (define e
      (let ()
        (semaphore-wait (runtime-face-lock rt))
        (define p (hash-ref (runtime-face-pending rt) did #f))
        (hash-remove! (runtime-face-pending rt) did)
        (hash-remove! (runtime-face-queued rt) did)
        (semaphore-post (runtime-face-lock rt))
        p))
    (when e
      (with-handlers ([exn:fail? (lambda (_) (void))])
        (match e
          [(list 'effect 'face/compute req did* version service-kind payload snapshot)
           (handle-face-compute! rt req did* version service-kind payload snapshot)]
          [(list 'effect 'face/compute req did* version service-kind payload)
           (handle-face-compute! rt req did* version service-kind payload #f)]
          [_ (void)])))
    (loop)))

;;; ════════════════ timer runtime ════════════════

(define (schedule-timer! rt id delay-ms)
  (define start (make-semaphore 0))
  (define token (gensym 'timer))
  (define t
    (thread
     (lambda ()
       (semaphore-wait start)
       (sleep (/ (max 0 delay-ms) 1000.0))
       (define active?
         (let ()
           (semaphore-wait (runtime-timer-lock rt))
           (define entry (hash-ref (runtime-timers rt) id #f))
           (define still? (and entry (eq? (car entry) token)))
           (when still? (hash-remove! (runtime-timers rt) id))
           (semaphore-post (runtime-timer-lock rt))
           still?))
       (when active?
         (async-channel-put (runtime-event-channel rt) (list 'timer id))))))
  (semaphore-wait (runtime-timer-lock rt))
  (define old (hash-ref (runtime-timers rt) id #f))
  (hash-set! (runtime-timers rt) id (list token t))
  (semaphore-post (runtime-timer-lock rt))
  (when old
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (kill-thread (cadr old))))
  (semaphore-post start))

(define (cancel-timer! rt id)
  (semaphore-wait (runtime-timer-lock rt))
  (define old (hash-ref (runtime-timers rt) id #f))
  (when old (hash-remove! (runtime-timers rt) id))
  (semaphore-post (runtime-timer-lock rt))
  (when old
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (kill-thread (cadr old)))))

;;; ════════════════ 启动 / 停止 ════════════════

(define (start-runtime program
                       #:event-channel [event-channel (make-async-channel)]
                       #:job-workers [job-workers 2]
                       #:io-workers [io-workers 1])
  (define services
    (if (program? program) (program-service-registry program) program))
  (define rt
    (runtime event-channel services
             (make-async-channel) (make-async-channel)
             '() '()
             (make-async-channel) '()
             (make-hash) (make-hash) (make-hash) (make-semaphore 1)
             (make-hash) (make-semaphore 1)
             (make-hash) (make-semaphore 1)
             #f))
  (set-runtime-job-workers!
   rt
   (for/list ([_ (in-range (max 1 job-workers))])
     (thread (lambda () (job-worker-loop rt)))))
  (set-runtime-io-workers!
   rt
   (for/list ([_ (in-range (max 1 io-workers))])
     (thread (lambda () (io-worker-loop rt)))))
  (set-runtime-face-workers!
   rt
   (list (thread (lambda () (face-worker-loop rt)))))
  rt)

(define (stop-runtime rt)
  (when (and rt (not (runtime-stopped? rt)))
    (set-runtime-stopped?! rt #t)
    (semaphore-wait (runtime-timer-lock rt))
    (define timer-threads
      (for/list ([entry (in-hash-values (runtime-timers rt))]) (cadr entry)))
    (hash-clear! (runtime-timers rt))
    (semaphore-post (runtime-timer-lock rt))
    (define threads
      (append (runtime-job-workers rt)
              (runtime-io-workers rt)
              (runtime-face-workers rt)
              timer-threads))
    (for ([t (in-list threads)])
      (when t
        (with-handlers ([exn:fail? (lambda (_) (void))])
          (kill-thread t)))))
  (void))

;;; ════════════════ effect dispatch ════════════════

(define (claim-job-id! rt id)
  (semaphore-wait (runtime-dispatch-lock rt))
  (define fresh? (not (hash-has-key? (runtime-dispatched rt) id)))
  (when fresh? (hash-set! (runtime-dispatched rt) id #t))
  (semaphore-post (runtime-dispatch-lock rt))
  fresh?)

(define (dispatch-effect! rt e)
  (when (and rt (pair? e) (eq? (car e) 'effect))
    (assert-effect-boundary! 'dispatch-effect! e)
    (match e
      [(list 'effect 'job/submit id _kind _payload _tag _snapshot)
       (when (claim-job-id! rt id)
         (async-channel-put (runtime-job-channel rt) e))]
      [(list 'effect 'job/submit id _kind _payload _tag)
       (when (claim-job-id! rt id)
         (async-channel-put (runtime-job-channel rt) e))]
      [(list 'effect (or 'fs/read 'fs/write 'fs/mkdir 'fs/rename 'fs/delete) _args ...)
       (async-channel-put (runtime-io-channel rt) e)]
      [(list 'effect 'face/compute _req did _version _service-kind _payload _snapshot)
       (semaphore-wait (runtime-face-lock rt))
       (hash-set! (runtime-face-pending rt) did e)
       (define already? (hash-has-key? (runtime-face-queued rt) did))
       (unless already?
         (hash-set! (runtime-face-queued rt) did #t))
       (semaphore-post (runtime-face-lock rt))
       (unless already?
         (async-channel-put (runtime-face-channel rt) did))]
      [(list 'effect 'face/compute _req did _version _service-kind _payload)
       (semaphore-wait (runtime-face-lock rt))
       (hash-set! (runtime-face-pending rt) did e)
       (define already? (hash-has-key? (runtime-face-queued rt) did))
       (unless already?
         (hash-set! (runtime-face-queued rt) did #t))
       (semaphore-post (runtime-face-lock rt))
       (unless already?
         (async-channel-put (runtime-face-channel rt) did))]
      [(list 'effect 'timer/schedule id delay-ms)
       (schedule-timer! rt id delay-ms)]
      [(list 'effect 'timer/cancel id)
       (cancel-timer! rt id)]
      [_ (void)]))
  (void))

(define (dispatch-effects! rt effects)
  (for ([e (in-list effects)]) (dispatch-effect! rt e))
  (void))

(define (runtime-dispatched-count rt)
  (semaphore-wait (runtime-dispatch-lock rt))
  (define n (hash-count (runtime-dispatched rt)))
  (semaphore-post (runtime-dispatch-lock rt))
  n)
