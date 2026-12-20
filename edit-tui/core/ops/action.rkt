#lang racket

;;; edit-tui/ops/action.rkt —— 纯 action 分发
;;;
;;; action 是纯数据列表：(action kind arg ...)。
;;; 内置 action 由 host workflow 处理；插件 action 由 program 注册的 owner handler 纯执行。
;;; 需要 IO 的流程只产出 effect；本模块不执行 IO。

(require (except-in racket/list range)
         "../api.rkt"
         "../model/world.rkt"
         "../model/session.rkt"
         "../model/program.rkt"
         "../model/plugin.rkt"
         "../model/query.rkt"
         "./surface.rkt"
         "./layout.rkt"
         "./session.rkt"
         "./workflow.rkt"
         "./hook.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide action
         run-actions
         resolve-action-effects)

(define (action kind . args) (cons 'action (cons kind args)))

(define (flash-world w msg)
  (world-with-session w (session-with-flash (world-session w) msg)))

(define (run-plugin-action caps w kind payload)
  (define entry (program-action-handler (caps-program caps) kind))
  (cond
    [(not entry) (values (record-error/flash w 'action #f kind
                                             (tr caps 'core.flash.unbound-action kind))
                         '())]
    [else
     (define owner (car entry))
     (define fn (cdr entry))
     (define ps (world-plugin-state w owner))
     (define-values (w2 ps2 fx failed?)
       (with-handlers ([exn:fail?
                        (lambda (e) (values w ps '() (exn-message e)))])
         (define-values (w* ps* fx*) (fn caps w ps payload))
         (values w* ps* fx* #f)))
     (cond
       [failed?
        (values (record-error/flash w2 'action owner kind
                                    (tr caps 'core.flash.plugin-action-failed
                                            owner kind failed?))
                '())]
       [else
        (values (world-set-plugin-state w2 owner ps2) fx)])]))

(define (run-one-action caps w a)
  (define kind (cadr a))
  (define args (cddr a))
  (define payload (cond [(null? args) #f]
                        [(null? (cdr args)) (car args)]
                        [else args]))
  (case kind
    [(flash) (values (flash-world w (format "~a" payload)) '())]
    [(quit) (request-quit! caps w (q-save-session? w))]
    [(open-file) (open-file! caps w payload)]
    [(close-buffer) (request-close-resource! caps w payload)]
    [(create-view) (world-create-view-for-resource! w payload caps)]
    [(delete-view) (world-delete-view! w payload caps)]
    [else (run-plugin-action caps w kind payload)]))

(define (run-actions caps w actions)
  (for/fold ([w w] [fx '()]) ([a (in-list actions)])
    (define-values (w* fx*) (run-one-action caps w a))
    (values w* (append fx fx*))))

;; 把 effects 里的 action 提前解释成 effect；其余 effect 原样保留（保持顺序）。
(define (resolve-action-effects caps w effects)
  (let loop ([w w] [queue effects] [out '()])
    (cond
      [(null? queue) (values w (reverse out))]
      [else
       (define e (car queue))
       (cond
         [(and (pair? e) (eq? (car e) 'action))
          (define-values (w* fx*) (run-one-action caps w e))
          (loop w* (append fx* (cdr queue)) out)]
         [else (loop w (cdr queue) (cons e out))])])))
