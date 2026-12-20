#lang racket

;;; edit-tui/ops/hook.rkt —— 纯 hook pipeline
;;;
;;; before hook:
;;;   fn(caps world plan ps) -> (values plan' ps' effects allow?)
;;; after hook:
;;;   fn(caps world change-ctx ps) -> (values world' ps' effects)
;;;
;;; 回调异常被捕获为纯 error/flash，保留该插件旧 ps；runner 统一按 owner 写回 ps。

(require "../api.rkt"
         "../model/session.rkt"
         "../model/error.rkt"
         "../model/world.rkt"
         "../model/program.rkt"
         "../model/plugin.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide (struct-out edit-plan)
         (struct-out change-context)
         make-edit-plan
         make-change-context
         run-before-hooks
         run-after-hooks
         record-error/flash)

(struct edit-plan
  (kind vid point text count caret-delta delete-plan result)
  #:transparent)

(define (make-edit-plan kind vid point
                        #:text [text #f]
                        #:count [count 1]
                        #:caret-delta [caret-delta 0]
                        #:delete-plan [delete-plan #f]
                        #:result [result #f])
  (edit-plan kind vid point text count caret-delta delete-plan result))

(struct change-context
  (vid doc-id base-version base-content-version version changes)
  #:transparent)

(define (make-change-context vid did base-version base-content-version version changes)
  (change-context vid did base-version base-content-version version changes))

(define (record-error/flash w source owner context msg)
  (define w1 (world-with-errors w (errors-add (world-errors w) 'error source owner context msg)))
  (world-with-session w1 (session-with-flash (world-session w1) (format "~a" msg))))

(define (run-before-hooks caps world operation plan)
  ;; validate -> transform
  (let loop-phase ([phases '(validate transform)] [w world] [p plan] [fx '()] [allow? #t])
    (cond
      [(or (not allow?) (null? phases))
       (values w p fx allow?)]
      [else
       (define phase (car phases))
       (define-values (w* p* fx* ok*)
         (for/fold ([w w] [p p] [fx fx] [ok allow?])
                   ([h (in-list (program-hooks (caps-program caps) operation phase))])
           (define owner (hook-owner h))
           (define ps (world-plugin-state w owner))
           (define-values (p2 ps2 fx2 ok2 failed?)
             (with-handlers ([exn:fail?
                              (lambda (e)
                                (values p ps '() #f (exn-message e)))])
               (define-values (p2 ps2 fx2 ok2)
                 ((hook-fn h) caps w p ps))
               (values p2 ps2 fx2 ok2 #f)))
           (define w2
             (if failed?
                 (record-error/flash w 'hook owner (hook-id h)
                                     (tr caps 'core.flash.plugin-hook-failed
                                             owner (hook-id h) failed?))
                 w))
           (define w3 (world-set-plugin-state w2 owner ps2))
           (values w3 p2 (append fx fx2) (if ok2 ok2 #f))))
       (loop-phase (cdr phases) w* p* fx* ok*)])))

(define (run-after-hooks caps world operation ctx)
  ;; derive -> observe；after 阶段不因返回 #f 中断（调用约定不返回 allow）。
  (let loop-phase ([phases '(derive observe)] [w world] [fx '()])
    (cond
      [(null? phases) (values w fx)]
      [else
       (define phase (car phases))
       (define-values (w* fx*)
         (for/fold ([w w] [fx fx])
                   ([h (in-list (program-hooks (caps-program caps) operation phase))])
           (define owner (hook-owner h))
           (define ps (world-plugin-state w owner))
           (define-values (w2 ps2 fx2 failed?)
             (with-handlers ([exn:fail?
                              (lambda (e)
                                (values w ps '() (exn-message e)))])
               (define-values (w2 ps2 fx2)
                 ((hook-fn h) caps w ctx ps))
               (values w2 ps2 fx2 #f)))
           (define w3
             (if failed?
                 (record-error/flash w2 'hook owner (hook-id h)
                                     (tr caps 'core.flash.plugin-hook-failed
                                             owner (hook-id h) failed?))
                 w2))
           (define w4 (world-set-plugin-state w3 owner ps2))
           (values w4 (append fx fx2))))
       (loop-phase (cdr phases) w* fx*)])))
