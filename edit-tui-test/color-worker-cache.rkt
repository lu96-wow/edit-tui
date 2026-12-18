#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/doc.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/plugins/racket-color.rkt"
         "../edit-tui/lang/racket/color/color.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/job/api.rkt")

(define (find-face-effect fx)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e) (eq? (car e) 'effect)
                          (eq? (cadr e) 'face/compute)))
    e))

;; 直接验证 face service 的缓存协议：第二次编辑走 color-edit*/lines，
;; 未受影响的行 role 向量复用同一对象。
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define (main x) x)\n(define (other y) y)\n"
               #:initial-name "cache.rkt"
               #:initial-path "/tmp/color-worker-cache.rkt"
               #:plugins (list racket-color-plugin)
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define registry (program-service-registry p))
  (define svc (service-lookup registry 'face/racket-color))
  (check-true (and svc #t))
  (define run-face (service-handler svc))

  (define-values (w1 fx1) (step caps w0 (list 'resize 80 24)))
  (define fe1 (find-face-effect fx1))
  (check-true (and fe1 #t))
  (define payload1 (list-ref fe1 6))
  (define resp1 (run-face w1 (list #f payload1)))
  ;; resp = (list token mode rows new-cache)
  (define token1 (car resp1))
  (define mode1 (cadr resp1))
  (define rows1 (caddr resp1))
  (define cache1 (cadddr resp1))
  (check-equal? mode1 'full)
  (check-true (pair? cache1))
  (define cs1 (cadr cache1))
  (check-true (and (color-state? cs1) #t))
  ;; 把首份结果真正应用到 world（记录 applied token）。
  (define ev1 (list 'face-result editor-doc-id
                    (q-doc-version w1 editor-doc-id)
                    token1 mode1 rows1))
  (define-values (w1a _fx1a) (step caps w1 ev1))
  (check-equal? (length rows1) 4)

  ;; 在 line1 编辑；payload 中应带 base/text content version、line edits、applied token。
  (define-values (wp _fp) (surface-set-point! caps w1a editor-vid 1 9))
  (define-values (w2 fx2) (surface-insert! caps wp editor-vid "Z"))
  (define fe2 (find-face-effect fx2))
  (check-true (and fe2 #t))
  (define payload2 (list-ref fe2 6))
  (check-equal? (length payload2) 7)
  (define did-p (list-ref payload2 0))
  (define base-v (list-ref payload2 1))
  (define text-v (list-ref payload2 2))
  (define kind (list-ref payload2 3))
  (check-equal? did-p editor-doc-id)
  (check-equal? kind 'edit)
  (check-equal? base-v (car cache1))
  (check-equal? (list-ref payload2 6) token1)
  (check-true (pair? (list-ref payload2 4)))

  (define resp2 (run-face w2 (list cache1 payload2)))
  (define token2 (car resp2))
  (define mode2 (cadr resp2))
  (define rows2 (caddr resp2))
  (define cache2 (cadddr resp2))
  (check-equal? mode2 'delta)
  (check-equal? (car cache2) text-v)
  (define cs2 (cadr cache2))
  (check-true (and (color-state? cs2) #t))
  ;; delta rows 形如 ((line . row) ...)，只包含受影响的行。
  (check-true (and (pair? rows2)
                   (andmap (lambda (p)
                             (and (pair? p)
                                  (exact-nonnegative-integer? (car p))
                                  (< (car p) 4)))
                           rows2)))
  (check-true (< (length rows2) 4))
  (check-true (and (member 1 (map car rows2)) #t))
  ;; line2 未受编辑影响：syntax role 向量对象复用。
  (check-eq? (vector-ref (color-state-syntax-roles cs1) 2)
             (vector-ref (color-state-syntax-roles cs2) 2))

  ;; 应用 delta 后再做行数变化编辑：delta 结果必须和 full 重算完全一致。
  (define ev2 (list 'face-result editor-doc-id
                    (q-doc-version w2 editor-doc-id)
                    token2 mode2 rows2))
  (define-values (w2a _fx2a) (step caps w2 ev2))
  (define-values (wnp _fpn) (surface-set-point! caps w2a editor-vid 1 0))
  (define-values (w3 fx3) (surface-insert! caps wnp editor-vid "Q\n"))
  (define fe3 (find-face-effect fx3))
  (check-true (and fe3 #t))
  (define payload3 (list-ref fe3 6))
  (check-equal? (list-ref payload3 6) token2)
  (define resp3 (run-face w3 (list cache2 payload3)))
  (define token3 (car resp3))
  (define mode3 (cadr resp3))
  (define rows3 (caddr resp3))
  (define cache3 (cadddr resp3))
  (check-equal? mode3 'delta)
  (define total3 (length (q-doc-lines w3 editor-doc-id)))
  (check-equal? total3 5)
  (check-true (< (length rows3) total3))
  (define ev3 (list 'face-result editor-doc-id
                    (q-doc-version w3 editor-doc-id)
                    token3 mode3 rows3))
  (define-values (w3a _fx3a) (step caps w3 ev3))
  ;; 同一 target 用无 cache 的服务重算 full rows 并应用，结果必须一致。
  (define resp-full (run-face w3 (list #f payload3)))
  (check-equal? (cadr resp-full) 'full)
  (check-equal? (length (caddr resp-full)) total3)
  (define ev-full (list 'face-result editor-doc-id
                        (q-doc-version w3 editor-doc-id)
                        (car resp-full) (cadr resp-full) (caddr resp-full)))
  (define-values (w3f _fx3f) (step caps w3 ev-full))
  (check-equal? (doc-faces (q-doc w3a editor-doc-id))
                (doc-faces (q-doc w3f editor-doc-id)))

  ;; 若主线程 applied token 不是 worker 上一份结果，必须回退 full rows。
  (define stale-payload (list-set payload3 6 #f))
  (define resp-stale (run-face w3 (list cache3 stale-payload)))
  (check-equal? (cadr resp-stale) 'full)
  (check-equal? (length (caddr resp-stale)) total3))

(displayln "edit-tui-test/color-worker-cache.rkt: ok")
