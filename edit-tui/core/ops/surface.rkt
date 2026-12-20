#lang racket

;;; edit-tui/ops/surface.rkt —— 操作面（纯 hook pipeline）
;;;
;;; 所有函数接收 caps + world，返回 (values world' effects)。
;;; 用户编辑顺序：
;;;   before hooks (validate -> transform)
;;;   raw 编辑
;;;   after hooks (derive -> observe)
;;;   changes hooks (derive -> observe)

(require (except-in racket/list range)
         racket/string
         "../api.rkt"
         "../model/query.rkt"
         "../model/doc.rkt"
         "../model/session.rkt"
         "../model/world.rkt"
         "../model/program.rkt"
         "./hook.rkt"
         "./edit.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide surface-insert!
         surface-delete!
         surface-paste!
         surface-move!
         surface-set-point!
         surface-select!
         surface-scroll!
         surface-ensure!
         surface-undo!
         surface-redo!
         surface-kill-line!
         surface-replace-range!
         surface-replace-lines!
         surface-replace-text!)

(define (current-point w vid)
  (or (q-view-point w vid) (point 0 0)))

(define (move-caret! w vid delta)
  (define dir (if (< delta 0) 'left 'right))
  (let loop ([w w] [n (abs delta)])
    (if (<= n 0)
        w
        (let-values ([(w* _) (world-raw-move! w vid dir #f)])
          (loop w* (sub1 n))))))

(define (change-base-versions w vid)
  ;; 记录 raw 编辑前的 (doc version, 内容 version)，供 changes hook 判断基准。
  (define did (q-view-doc-id w vid))
  (values (and did (q-doc-version w did))
          (and did (q-doc-content-version w did))))

(define (run-change-hooks caps w vid base-version base-content-version changes)
  (define did (q-view-doc-id w vid))
  (cond
    [(or (not did) (null? changes)) (values w '())]
    [else
     (define version (q-doc-version w did))
     (define ctx (make-change-context vid did base-version base-content-version
                                      version changes))
     (run-after-hooks caps w 'changes ctx)]))

;; 先记下编辑前版本，执行 raw 变换，再把产生的 changes 送进 hooks。
;; raw : world -> (values world' changes)
(define (run-raw-change! caps w vid raw)
  (define-values (base-version base-content-version) (change-base-versions w vid))
  (define-values (w1 changes) (raw w))
  (define-values (w2 fx)
    (run-change-hooks caps w1 vid base-version base-content-version changes))
  (values w2 fx))

(define (surface-insert! caps w vid text)
  (cond
    [(not (q-view w vid)) (values w '())]
    [else
     (define plan0 (make-edit-plan 'insert vid (current-point w vid) #:text text))
     (define-values (w1 plan1 fx1 allow?)
       (run-before-hooks caps w 'insert plan0))
     (cond
       [(not allow?) (values w1 fx1)]
       [else
        (define did0 (q-view-doc-id w1 vid))
        (define-values (base-version base-content-version)
          (change-base-versions w1 vid))
        (define text* (or (edit-plan-text plan1) ""))
        (define-values (w2 changes)
          (if (zero? (string-length text*))
              (values w1 '())
              (world-raw-insert! w1 vid text*)))
        (define w3 (move-caret! w2 vid (edit-plan-caret-delta plan1)))
        (define plan2
          (struct-copy edit-plan plan1
                       [point (current-point w3 vid)]
                       [result changes]))
        (define-values (w4 fx3) (run-after-hooks caps w3 'insert plan2))
        (define-values (w5 fx4) (run-change-hooks caps w4 vid base-version base-content-version changes))
        (values w5 (append fx1 fx3 fx4))])]))

(define (surface-delete! caps w vid kind)
  (cond
    [(not (q-view w vid)) (values w '())]
    [else
     (define plan0 (make-edit-plan kind vid (current-point w vid) #:count 1))
     (define-values (w1 plan1 fx1 allow?)
       (run-before-hooks caps w 'delete plan0))
     (cond
       [(not allow?) (values w1 fx1)]
       [else
        (define did0 (q-view-doc-id w1 vid))
        (define-values (base-version base-content-version)
          (change-base-versions w1 vid))
        (define pre-doc (and did0 (q-doc w1 did0)))
        (define n (max 0 (edit-plan-count plan1)))
        (define plan-ops
          (or (edit-plan-delete-plan plan1)
              (for/list ([_ (in-range n)]) kind)))
        (define-values (w2 changes)
          (for/fold ([w w1] [chs '()])
                    ([k (in-list plan-ops)])
            (define-values (w* c*)
              (case k
                [(backspace) (world-raw-backspace! w vid)]
                [(delete) (world-raw-delete! w vid)]
                [else (error 'surface-delete! "未知 delete kind：~a" k)]))
            (values w* (append chs c*))))
        (define w2a
          (if (and did0 pre-doc (pair? changes))
              (world-single-undo-step! w2 did0 pre-doc)
              w2))
        (define w3 (move-caret! w2a vid (edit-plan-caret-delta plan1)))
        (define plan2
          (struct-copy edit-plan plan1
                       [point (current-point w3 vid)]
                       [result changes]))
        (define-values (w4 fx3) (run-after-hooks caps w3 'delete plan2))
        (define-values (w5 fx4) (run-change-hooks caps w4 vid base-version base-content-version changes))
        (values w5 (append fx1 fx3 fx4))])]))

(define (surface-paste! caps w vid bytes)
  (define text (if (bytes? bytes) (bytes->string/utf-8 bytes) bytes))
  (run-raw-change! caps w vid (lambda (w*) (world-raw-paste! w* vid text))))

(define (surface-move! caps w vid dir [extend? #f])
  (let-values ([(w* _) (world-raw-move! w vid dir extend? (q-view-height w vid))])
    (values w* '())))

(define (surface-set-point! caps w vid line col [extend? #f])
  (let-values ([(w* _) (world-raw-set-point! w vid line col extend?)])
    (values w* '())))

(define (surface-select! caps w vid sels)
  (let-values ([(w* _) (world-raw-select! w vid sels)])
    (values w* '())))

(define (surface-scroll! caps w vid which)
  (let-values ([(w* _) (world-raw-scroll! w vid which)])
    (values w* '())))

(define (surface-ensure! caps w vid)
  (let-values ([(w* _) (world-raw-ensure! w vid)])
    (values w* '())))

(define (surface-undo! caps w vid)
  (run-raw-change! caps w vid (lambda (w*) (world-raw-undo! w* vid))))

(define (surface-redo! caps w vid)
  (run-raw-change! caps w vid (lambda (w*) (world-raw-redo! w* vid))))

(define (surface-kill-line! caps w vid)
  (run-raw-change! caps w vid (lambda (w*) (world-raw-kill-line! w* vid))))

(define (flash-msg w msg)
  (values (world-with-session w (session-with-flash (world-session w) msg)) '()))

(define (user-view? w vid)
  (define did (q-view-doc-id w vid))
  (and did (equal? (q-doc-role w did) 'user)))

(define (surface-replace-range! caps w vid r text)
  (cond
    [(not (user-view? w vid))
     (flash-msg w (tr caps 'core.flash.replace-range-not-user-doc))]
    [else
     (run-raw-change! caps w vid
                      (lambda (w*) (world-raw-replace-range! w* vid r text)))]))

(define (surface-replace-text! caps w vid text)
  (define old-text (q-view-text w vid))
  (cond
    [(not old-text)
     (flash-msg w (tr caps 'core.flash.replace-text-no-view))]
    [(not (user-view? w vid))
     (flash-msg w (tr caps 'core.flash.replace-range-not-user-doc))]
    [else
     (run-raw-change! caps w vid
                      (lambda (w*) (world-raw-replace-text! w* vid text)))]))

(define (surface-replace-lines! caps w vid start-line end-line lines)
  (cond
    [(not (user-view? w vid))
     (flash-msg w (tr caps 'core.flash.replace-lines-not-user-doc))]
    [else
     (define old-text (q-view-text w vid))
     (define old-lines (and old-text (string-split old-text "\n" #:trim? #f)))
     (define n (and old-lines (length old-lines)))
     (cond
       [(or (not n)
            (not (exact-nonnegative-integer? start-line))
            (not (exact-nonnegative-integer? end-line))
            (> start-line end-line)
            (> end-line n))
        (flash-msg w (tr caps 'core.flash.replace-lines-bad-range))]
       [else
        (run-raw-change!
         caps w vid
         (lambda (w*) (world-raw-replace-lines! w* vid start-line end-line lines)))])]))
