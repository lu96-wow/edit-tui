#lang racket

;;; edit-tui/ops/runtime.rkt —— 插件 runtime / jobs / timers（纯）
;;;
;;; 回调纯执行；异常转为 error/flash；job/timer 只更新纯账本并产出 effect。

(require (except-in racket/list range)
         "../api.rkt"
         "../job/api.rkt"
         "../model/world.rkt"
         "../model/session.rkt"
         "../model/program.rkt"
         "../model/plugin.rkt"
         "../model/query.rkt"
         "../model/overlay.rkt"
         "../event.rkt"
         "./hook.rkt"
         "./workflow.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide run-plugin-syncs
         run-plugin-overlays
         run-plugin-timer-handlers
         run-plugin-job-handlers
         run-plugin-face-handlers
         active-key-owner
         submit-job!
         schedule-timer!
         cancel-timer-effect
         job-result-event)

;; event 用纯列表： (job-result id kind result tag)
(define (job-result-event id kind result tag)
  (list 'job-result id kind result tag))

(define (record-failure caps w owner callback e)
  (record-error/flash w 'plugin owner callback
                      (tr caps 'core.flash.plugin-callback-failed owner callback (exn-message e))))

(define (plugin-has-service? p kind)
  (for/or ([svc (in-list (plugin-spec-services p))])
    (equal? (service-name svc) kind)))

(define (run-plugin-syncs caps w)
  (for/fold ([w w] [fx '()]) ([p (in-list (program-plugins (caps-program caps)))])
    (define fn (plugin-spec-sync p))
    (cond
      [(not fn) (values w fx)]
      [else
       (define owner (plugin-spec-id p))
       (define ps (world-plugin-state w owner))
       (define-values (w2 ps2 fx2 failed?)
         (with-handlers ([exn:fail? (lambda (e) (values w ps '() e))])
           (define-values (w* ps* fx*) (fn caps w ps))
           (values w* ps* fx* #f)))
       (cond
         [failed?
          (values (record-failure caps w2 owner 'sync failed?) fx)]
         [else
          (values (world-set-plugin-state w2 owner ps2) (append fx fx2))])])))

(define (overlay-visible? w ov)
  ;; 锚定到 view 的 overlay 只在该 view 属于当前编辑区时渲染。
  (define anchor (editor-overlay-anchor-view-id ov))
  (or (not anchor) (q-view-in-current-area? w anchor)))

(define (run-plugin-overlays caps w)
  (for/fold ([w w] [ovs '()])
             ([p (in-list (program-plugins (caps-program caps)))])
    (define fn (plugin-spec-overlays p))
    (cond
      [(not fn) (values w ovs)]
      [else
       (define owner (plugin-spec-id p))
       (define ps (world-plugin-state w owner))
       (define-values (w2 ovs2 failed?)
         (with-handlers ([exn:fail? (lambda (e) (values w '() e))])
           (values w (fn w ps) #f)))
       (if failed?
           (values (record-failure caps w2 owner 'overlay failed?) ovs)
           (values w2
                   (append ovs
                           (filter (lambda (ov) (overlay-visible? w2 ov)) ovs2))))])))

(define (run-plugin-timer-handlers caps w ev)
  (for/fold ([w w] [fx '()]) ([p (in-list (program-plugins (caps-program caps)))])
    (define fn (plugin-spec-handle-timer p))
    (cond
      [(not fn) (values w fx)]
      [else
       (define owner (plugin-spec-id p))
       (define ps (world-plugin-state w owner))
       (define-values (w2 ps2 fx2 failed?)
         (with-handlers ([exn:fail? (lambda (e) (values w ps '() e))])
           (define-values (w* ps* fx*) (fn caps w ps ev))
           (values w* ps* fx* #f)))
       (cond
         [failed?
          (values (record-failure caps w2 owner 'timer failed?) fx)]
         [else
          (values (world-set-plugin-state w2 owner ps2) (append fx fx2))])])))

(define (run-plugin-job-handlers caps w ev)
  (define id (list-ref ev 1))
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (define ev* (list 'job-result id kind result tag))
  (for/fold ([w w] [fx '()]) ([p (in-list (program-plugins (caps-program caps)))])
    (define fn (plugin-spec-handle-job p))
    (cond
      [(not fn) (values w fx)]
      [else
       (define owner (plugin-spec-id p))
       (define ps (world-plugin-state w owner))
       (define-values (w2 ps2 fx2 failed?)
         (with-handlers ([exn:fail? (lambda (e) (values w ps '() e))])
           (define-values (w* ps* fx*) (fn caps w ps ev*))
           (values w* ps* fx* #f)))
       (cond
         [failed?
          (values (record-failure caps w2 owner 'job-result failed?) fx)]
         [else
          (values (world-set-plugin-state w2 owner ps2) (append fx fx2))])])))

(define (run-plugin-face-handlers caps w did version token mode rows)
  (for/fold ([w w] [fx '()]) ([p (in-list (program-plugins (caps-program caps)))])
    (define fn (plugin-spec-handle-face p))
    (cond
      [(not fn) (values w fx)]
      [else
       (define owner (plugin-spec-id p))
       (define ps (world-plugin-state w owner))
       (define-values (w2 ps2 fx2 failed?)
         (with-handlers ([exn:fail? (lambda (e) (values w ps '() e))])
           (define-values (w* ps* fx*)
             (fn caps w ps did version token mode rows))
           (values w* ps* fx* #f)))
       (cond
         [failed?
          (values (record-failure caps w2 owner 'face-result failed?) fx)]
         [else
          (values (world-set-plugin-state w2 owner ps2) (append fx fx2))])])))

(define (active-key-owner caps w)
  (for/or ([p (in-list (program-plugins (caps-program caps)))])
    (define fn (plugin-spec-key-owner p))
    (and fn
         (let ([owner (plugin-spec-id p)])
           (with-handlers ([exn:fail? (lambda (_) #f)])
             (fn w (world-plugin-state w owner)))))))

(define (submit-job! caps w kind payload [tag #f] [snapshot w])
  (define-values (sess* j) (session-submit-job (world-session w) kind payload tag))
  (define w1 (world-with-session w sess*))
  (values w1 (list (effect 'job/submit (job-id j) kind payload tag snapshot)) j))

(define (schedule-timer! w delay-ms)
  (define-values (tid sess*) (session-alloc-timer-id (world-session w)))
  (define w1 (world-with-session w sess*))
  (values w1 (list (effect 'timer/schedule tid delay-ms)) tid))

(define (cancel-timer-effect tid)
  (list (effect 'timer/cancel tid)))
