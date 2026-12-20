#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/resource.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/session.rkt"
         "../edit-tui/core/ops/workflow.rkt"
         "../edit-tui/core/api.rkt")

(define (find-effect fx kind)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e) (eq? (car e) 'effect) (eq? (cadr e) kind)))
    e))

(define (make-env)
  (define-values (program w)
    (bootstrap #:initial-text "abc"
               #:initial-name "a.txt"
               #:initial-path "/tmp/edit-test-a.txt"
               #:plugins '()
               #:screen (rect 0 0 80 24)))
  (values program (make-caps program) w))

;; ── 1. dirty quit: y 保存后自动继续 quit ─────────────────────────────
(let-values ([(program caps w0) (make-env)])
  (define-values (w1 _unused1) (step caps w0 (list 'key (key 'x))))
  (check-true (resource-dirty? (q-resource-for-doc w1 1) (q-doc-version w1 1)))

  (define-values (wq _unused2) (request-quit! caps w1 #t))
  (check-equal? (q-modal wq) 'input)

  (define-values (wq2 _unused3) (step caps wq (list 'key (key 'y))))
  (define-values (wq3 fx) (step caps wq2 (list 'key (key 'enter))))
  (define eff (find-effect fx 'fs/write))
  (check-true (and eff #t))
  (define req (caddr eff))
  (define-values (wq4 _unused4) (step caps wq3 (list 'io-result req #t #t)))
  (check-true (q-quit? wq4))
  (check-false (resource-dirty? (q-resource-for-doc wq4 1) (q-doc-version wq4 1))))

;; ── 2. dirty quit: nall 直接退出 ────────────────────────────────────
(let-values ([(program caps w0) (make-env)])
  (define-values (w1 _unused5) (step caps w0 (list 'key (key 'x))))
  (define-values (wq _unused6) (request-quit! caps w1 #f))
  (define-values (wq2 _unused7) (step caps wq (list 'key (key 'n))))
  (define-values (wq3 _unused8) (step caps wq2 (list 'key (key 'a))))
  (define-values (wq4 _unused9) (step caps wq3 (list 'key (key 'l))))
  (define-values (wq5 _unused10) (step caps wq4 (list 'key (key 'l))))
  (define-values (wq6 fx) (step caps wq5 (list 'key (key 'enter))))
  (check-true (q-quit? wq6))
  (check-true (null? fx)))

;; ── 3. 两个 dirty resource：all 顺序保存后退出 ──────────────────────
(let-values ([(program caps w0) (make-env)])
  (define-values (wo fx-open) (open-file! caps w0 "/tmp/edit-test-b.txt"))
  (define ireq (caddr (find-effect fx-open 'fs/read)))
  (define-values (w1 _unused11) (step caps wo (list 'io-result ireq #t "bbb")))
  ;; 取消 placement，直接编辑第二个 doc
  (define-values (w1a _unused12) (placement-cancel w1 caps))
  (define r2 (for/first ([r (in-list (resources-list (q-resources w1a)))]
                          #:when (equal? (resource-path r) "/tmp/edit-test-b.txt"))
               r))
  (check-true (and r2 #t))
  (define vid2 (car (q-view-ids-for-doc w1a (resource-doc-id r2))))
  (define-values (w2 _unused13) (surface-insert! caps w1a vid2 "!"))
  (define-values (w3 _unused14) (surface-insert! caps w2 1 "!"))
  (check-equal? (length (filter (lambda (r)
                                 (resource-dirty? r (q-doc-version w3 (resource-doc-id r))))
                               (resources-list (q-resources w3))))
                2)
  (define-values (wq _unused15) (request-quit! caps w3 #f))
  ;; 回答 all
  (define-values (wq2 _unused16) (step caps wq (list 'key (key 'a))))
  (define-values (wq3 _unused17) (step caps wq2 (list 'key (key 'l))))
  (define-values (wq4 _unused18) (step caps wq3 (list 'key (key 'l))))
  (define-values (wq5 fx1) (step caps wq4 (list 'key (key 'enter))))
  (define eff1 (find-effect fx1 'fs/write))
  (check-true (and eff1 #t))
  (define-values (wq6 fx2) (step caps wq5 (list 'io-result (caddr eff1) #t #t)))
  (define eff2 (find-effect fx2 'fs/write))
  (check-true (and eff2 #t))
  (define-values (wq7 fx3) (step caps wq6 (list 'io-result (caddr eff2) #t #t)))
  (check-true (q-quit? wq7))
  (check-true (null? fx3)))

;; ── 4. dirty close: y 保存后关闭；n 直接关闭 ────────────────────────
(let-values ([(program caps w0) (make-env)])
  (define-values (w1 _unused19) (step caps w0 (list 'key (key 'x))))
  (define-values (wc fx0) (request-close-resource! caps w1 1))
  (check-equal? fx0 '())
  (check-equal? (q-modal wc) 'input)
  (define-values (wc2 _unused20) (step caps wc (list 'key (key 'y))))
  (define-values (wc3 fx1) (step caps wc2 (list 'key (key 'enter))))
  (define eff (find-effect fx1 'fs/write))
  (check-true (and eff #t))
  (define-values (wc4 _unused21) (step caps wc3 (list 'io-result (caddr eff) #t #t)))
  (check-false (q-resource-for-doc wc4 1))
  (check-false (q-doc wc4 1)))

(let-values ([(program caps w0) (make-env)])
  (define-values (w1 _unused22) (step caps w0 (list 'key (key 'x))))
  (define-values (wc _unused23) (request-close-resource! caps w1 1))
  (define-values (wc2 _unused24) (step caps wc (list 'key (key 'n))))
  (define-values (wc3 fx) (step caps wc2 (list 'key (key 'enter))))
  (check-true (null? fx))
  (check-false (q-resource-for-doc wc3 1))
  (check-false (q-doc wc3 1)))
