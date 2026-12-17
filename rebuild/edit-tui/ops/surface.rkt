#lang racket

;;; rebuild/edit-tui/ops/surface.rkt —— 操作面（纯 hook pipeline）
;;;
;;; 所有函数接收 caps + world，返回 (values world' effects)。
;;; 用户编辑顺序：
;;;   before hooks (validate -> transform)
;;;   raw 编辑
;;;   after hooks (derive -> observe)
;;;   changes hooks (derive -> observe)

(require (except-in racket/list range)
         "../core/api.rkt"
         "../model/query.rkt"
         "../model/doc.rkt"
         "../model/session.rkt"
         "../model/world.rkt"
         "../model/program.rkt"
         "hook.rkt"
         "edit.rkt"
         "../model/query.rkt"
         "../model/doc.rkt")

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

(define (run-change-hooks caps w vid base-version changes)
  (define did (q-view-doc-id w vid))
  (cond
    [(or (not did) (null? changes)) (values w '())]
    [else
     (define version (q-doc-version w did))
     (define ctx (make-change-context vid did base-version version changes))
     (run-after-hooks caps w 'changes ctx)]))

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
        (define base-version (and did0 (q-doc-version w1 did0)))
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
        (define-values (w5 fx4) (run-change-hooks caps w4 vid base-version changes))
        (values w5 (append fx1 fx3 fx4))])]))

(define (surface-delete! caps w vid kind)
  (cond
    [(not (q-view w vid)) (values w '())]
    [else
     (define plan0 (make-edit-plan 'delete vid (current-point w vid) #:count 1))
     (define-values (w1 plan1 fx1 allow?)
       (run-before-hooks caps w 'delete plan0))
     (cond
       [(not allow?) (values w1 fx1)]
       [else
        (define did0 (q-view-doc-id w1 vid))
        (define base-version (and did0 (q-doc-version w1 did0)))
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
        (define-values (w5 fx4) (run-change-hooks caps w4 vid base-version changes))
        (values w5 (append fx1 fx3 fx4))])]))

(define (surface-paste! caps w vid bytes)
  (define text (if (bytes? bytes) (bytes->string/utf-8 bytes) bytes))
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-paste! w vid text))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))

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
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-undo! w vid))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))

(define (surface-redo! caps w vid)
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-redo! w vid))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))

(define (surface-kill-line! caps w vid)
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-kill-line! w vid))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))

(define (surface-replace-range! caps w vid r text)
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-replace-range! w vid r text))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))

(define (surface-replace-text! caps w vid text)
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-replace-text! w vid text))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))

(define (surface-replace-lines! caps w vid start-line end-line lines)
  (define did (q-view-doc-id w vid))
  (define base-version (and did (q-doc-version w did)))
  (define-values (w1 changes) (world-raw-replace-lines! w vid start-line end-line lines))
  (define-values (w2 fx) (run-change-hooks caps w1 vid base-version changes))
  (values w2 fx))
