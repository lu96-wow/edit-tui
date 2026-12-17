#lang racket

;;; rebuild/edit-tui/model/session.rkt —— 宿主会话纯状态
;;;
;;; session 与 editor core 正交：
;;;   modal   : #f | 'input | (placement vid) | (command-mode owner mode-id)
;;;   pointer : #f | (drag ...) | (select-drag pane-id view-id)
;;;   find    : #f | (find-state ...)
;;;   jobs    : core/job 的纯账本
;;;   errors  : (listof (error time severity source owner context message)) 最新在前
;;;   pending-ops : hash req-id -> 纯流程描述符（替代 continuation）
;;;   input-seed  : 输入栏持久 seed

(require "../core/job/api.rkt")

(provide (struct-out input-state)
         (struct-out find-state)
         (struct-out session)
         make-input-state
         make-session
         session-active-input
         session-with-pending
         session-with-pending-scope
         session-clear-pending
         session-with-flash
         session-clear-flash
         session-with-modal
         session-with-input-seed
         session-with-pointer
         session-with-find
         session-with-jobs
         session-with-errors
         session-with-pending-ops
         session-with-next-req-id
         session-with-next-timer-id
         session-with-async
         session-with-quit
         session-with-save-session
         session-alloc-req-id
         session-alloc-timer-id
         session-submit-job
         session-finish-job
         session-forget-job
         session-pending-jobs
         session-add-error
         session-clear-errors)

(struct input-state
  (active? pane-id input-view status-view kind prompt text cursor prev-focus context)
  #:transparent)

(struct find-state
  (query target-vid target-version matches index)
  #:transparent)

(struct session
  (pending pending-scope quit? save-session? flash
   modal input-seed pointer find
   jobs errors pending-ops next-req-id next-timer-id async?)
  #:transparent)

(define (make-input-state #:pane-id [pane-id 'status]
                          #:input-view [input-view 5]
                          #:status-view [status-view 2])
  (input-state #f pane-id input-view status-view #f "" "" 0 #f #f))

(define (make-session
         #:pending [pending '()]
         #:pending-scope [pending-scope #f]
         #:quit? [quit? #f]
         #:save-session? [save-session? #t]
         #:flash [flash ""]
         #:modal [modal #f]
         #:input-seed [input-seed (make-input-state)]
         #:pointer [pointer #f]
         #:find [find #f]
         #:jobs [jobs empty-job-ledger]
         #:errors [errors '()]
         #:pending-ops [pending-ops (hash)]
         #:next-req-id [next-req-id 1]
         #:next-timer-id [next-timer-id 1]
         #:async? [async? #f])
  (session pending pending-scope quit? save-session? flash
           modal input-seed pointer find jobs errors pending-ops
           next-req-id next-timer-id async?))

(define (session-active-input s)
  (and (eq? (session-modal s) 'input)
       (let ([in (session-input-seed s)])
         (and in (input-state-active? in) in))))

(define (session-with-pending s pending)
  (struct-copy session s [pending pending]))
(define (session-with-pending-scope s scope)
  (struct-copy session s [pending-scope scope]))
(define (session-clear-pending s)
  (if (and (null? (session-pending s)) (not (session-pending-scope s)))
      s
      (struct-copy session s [pending '()] [pending-scope #f])))
(define (session-with-flash s text)
  (struct-copy session s [flash (or text "")]))
(define (session-clear-flash s)
  (if (string=? (session-flash s) "") s (struct-copy session s [flash ""])))
(define (session-with-modal s modal)
  (struct-copy session s [modal modal]))
(define (session-with-input-seed s in)
  (struct-copy session s [input-seed in]))
(define (session-with-pointer s p)
  (struct-copy session s [pointer p]))
(define (session-with-find s f)
  (struct-copy session s [find f]))
(define (session-with-jobs s j)
  (struct-copy session s [jobs j]))
(define (session-with-errors s e)
  (struct-copy session s [errors e]))
(define (session-with-pending-ops s ops)
  (struct-copy session s [pending-ops ops]))
(define (session-with-next-req-id s id)
  (struct-copy session s [next-req-id id]))
(define (session-with-next-timer-id s id)
  (struct-copy session s [next-timer-id id]))
(define (session-with-async s a)
  (struct-copy session s [async? (and a #t)]))
(define (session-with-quit s q)
  (struct-copy session s [quit? (and q #t)]))
(define (session-with-save-session s v)
  (struct-copy session s [save-session? (and v #t)]))

(define (session-alloc-req-id s)
  (define id (session-next-req-id s))
  (values id (session-with-next-req-id s (add1 id))))

(define (session-alloc-timer-id s)
  (define id (session-next-timer-id s))
  (values id (session-with-next-timer-id s (add1 id))))

(define (session-submit-job s kind payload [tag #f])
  (define-values (ledger j) (job-submit (session-jobs s) kind payload tag))
  (values (session-with-jobs s ledger) j))

(define (session-finish-job s id result)
  (define ledger (job-finish (session-jobs s) id result))
  (if (eq? ledger (session-jobs s)) s (session-with-jobs s ledger)))

(define (session-forget-job s id)
  (define ledger (job-forget (session-jobs s) id))
  (if (eq? ledger (session-jobs s)) s (session-with-jobs s ledger)))

(define (session-pending-jobs s)
  (job-pending (session-jobs s)))

(define max-errors 500)

(define (session-add-error s severity source owner context message
                           #:time [time 0])
  (define e (list 'error time severity source owner context
                  (if (and (string? message) (string=? message ""))
                      "(no message)"
                      (format "~a" message))))
  (define errs (cons e (session-errors s)))
  (session-with-errors s (if (> (length errs) max-errors)
                             (take errs max-errors)
                             errs)))

(define (session-clear-errors s)
  (if (null? (session-errors s)) s (session-with-errors s '())))
