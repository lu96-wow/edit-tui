#lang racket

(require rackunit
         racket/async-channel
         racket/file
         racket/path
         "../edit-tui/core/job/api.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/plugins/workspace.rkt"
         "../edit-tui/lang/racket/api.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/host/runtime.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/core/api.rkt")

(define (next-event ch [timeout 5])
  (define deadline (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (let loop ()
    (define v (async-channel-try-get ch))
    (cond
      [v v]
      [(>= (current-inexact-milliseconds) deadline) #f]
      [else (sleep 0.005) (loop)])))

;; ── 1. runtime job / timer / io 协议 ────────────────────────────────
(define echo-service (service 'echo (lambda (p) (list 'echo p))))
(define boom-service (service 'boom (lambda (_p) (error "boom"))))
(define rt-program
  (make-program #:services (list echo-service boom-service)))
(define rt (start-runtime rt-program #:job-workers 2 #:io-workers 1))
(define ch (runtime-event-channel rt))

(dispatch-effects! rt (list (list 'effect 'job/submit 1 'echo '(a b) '(tag))))
(match-define (list 'job-result id kind result tag) (next-event ch))
(check-equal? id 1)
(check-equal? kind 'echo)
(check-equal? result '(echo (a b)))
(check-equal? tag '(tag))

;; 重复派发同一 job-id 幂等：不再产生第二个结果。
(dispatch-effects! rt (list (list 'effect 'job/submit 1 'echo '(dup) '(tag))))
(check-false (next-event ch 0.2))

;; service 异常转 job-error。
(dispatch-effects! rt (list (list 'effect 'job/submit 2 'boom '() #f)))
(match-define (list 'job-result id2 kind2 result2 _tag2) (next-event ch))
(check-equal? id2 2)
(check-equal? kind2 'boom)
(check-true (job-error? result2))
(check-equal? (runtime-dispatched-count rt) 2)

;; timer 到期发 (timer id)。
(dispatch-effects! rt (list (list 'effect 'timer/schedule 7 30)))
(check-equal? (next-event ch 3) '(timer 7))

;; cancel 后不再发事件。
(dispatch-effects! rt (list (list 'effect 'timer/schedule 8 120)))
(dispatch-effects! rt (list (list 'effect 'timer/cancel 8)))
(check-false (next-event ch 0.3))

;; fs/write + fs/read 走 io worker。
(define tmp (build-path (find-system-path 'temp-dir)
                        (format "edit-tui-async-~a.txt" (gensym))))
(dispatch-effects! rt (list (list 'effect 'fs/write 3 (path->string tmp) "hello async")))
(check-equal? (next-event ch) (list 'io-result 3 #t #t))
(dispatch-effects! rt (list (list 'effect 'fs/read 4 (path->string tmp))))
(check-equal? (next-event ch) (list 'io-result 4 #t "hello async"))
(when (file-exists? tmp) (delete-file tmp))

;; fs/mkdir / fs/rename / fs/delete 也走 io worker。
(define tmp-dir (build-path (find-system-path (quote temp-dir))
                            (format "edit-tui-rtdir-~a" (gensym))))
(define tmp-dir2 (build-path (find-system-path (quote temp-dir))
                            (format "edit-tui-rtdir2-~a" (gensym))))
(dispatch-effects! rt (list (list 'effect 'fs/mkdir 5 (path->string tmp-dir))))
(check-equal? (next-event ch) (list 'io-result 5 #t #t))
(dispatch-effects! rt (list (list 'effect 'fs/rename 6
                                  (path->string tmp-dir) (path->string tmp-dir2))))
(check-equal? (next-event ch) (list 'io-result 6 #t #t))
(check-true (directory-exists? tmp-dir2))
(dispatch-effects! rt (list (list 'effect 'fs/delete 7 (path->string tmp-dir2) 'dir)))
(check-equal? (next-event ch) (list 'io-result 7 #t #t))
(check-false (directory-exists? tmp-dir2))

(stop-runtime rt)
(stop-runtime rt) ; 幂等

;; ── 2. headless 同步解释器可注入 mock IO ───────────────────────────
(define empty-reg (make-service-registry '()))
(check-equal?
 (run-effects (list (list 'effect 'fs/read 9 "/mock"))
              empty-reg
              #:io-read (lambda (_p) "MOCK"))
 '((io-result 9 #t "MOCK")))
(check-equal?
 (run-effects (list (list 'effect 'fs/write 10 "/mock" "X"))
              empty-reg
              #:io-write (lambda (_p _t) #t))
 '((io-result 10 #t #t)))

;; ── 3. 端到端：async workspace timer -> job -> CAS 安装 ────────────
(let ()
  (define-values (program w0)
    (bootstrap #:initial-text "#lang racket\n(define alpha 1)\n"
               #:initial-name "a.rkt"
               #:initial-path "/tmp/edit-test-workspace.rkt"
               #:plugins (list workspace-plugin)
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps program))
  (define art (start-runtime program #:job-workers 2 #:io-workers 1))
  (define ach (runtime-event-channel art))
  (define-values (w0p _u0) (surface-set-point! caps w0 editor-vid 2 0))
  (define-values (w1 fx1) (step caps w0p (list 'key (key 'x))))
  (define timer-eff
    (for/first ([e (in-list fx1)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'timer/schedule)))
      e))
  (check-true (and timer-eff #t))
  (dispatch-effects! art fx1)
  (define tev (next-event ach 3))
  (check-equal? (car tev) 'timer)
  (define-values (w2 fx2) (step caps w1 tev))
  (define job-eff
    (for/first ([e (in-list fx2)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'job/submit)))
      e))
  (check-true (and job-eff #t))
  (dispatch-effects! art fx2)
  (define jev (next-event ach 5))
  (check-equal? (car jev) 'job-result)
  (define-values (w3 _fx3) (step caps w2 jev))
  (define ws (q-workspace w3))
  (check-true (and (workspace? ws) (workspace-doc ws editor-doc-id) #t))
  (check-equal? (document-entry-version (workspace-doc ws editor-doc-id))
                (q-doc-version w3 editor-doc-id))
  (check-equal? (length (session-pending-jobs (world-session w3))) 0)
  (stop-runtime art))
