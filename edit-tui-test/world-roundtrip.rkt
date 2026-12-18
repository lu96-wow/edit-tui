#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/persist/snapshot.rkt"
         "../edit-tui/core/api.rkt")

(define-values (program w0)
  (bootstrap #:initial-text "hello\nworld"
             #:initial-name "a.txt"
             #:initial-path "/tmp/a.txt"
             #:plugins '()
             #:screen (rect 0 0 40 12)))

(define caps (make-caps program))
(define-values (w1 _fx1) (step caps w0 (list 'key (key 'x))))

(check-equal? (q-doc-text w1 1) "xhello\nworld")

(define sexpr (world->sexpr w1))
(define w2 (sexpr->world sexpr))
(check-true (equal? sexpr (world->sexpr w2)))
(check-equal? (q-doc-text w2 1) "xhello\nworld")

(define snap (snapshot-world w1))
(check-equal? (cadr snap) snapshot-schema)
(define-values (program2 base2)
  (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
             #:screen (rect 0 0 40 12)))
(define-values (w3 ok?) (restore-world base2 snap))
(check-true ok?)
(check-equal? (q-doc-text w3 1) "xhello\nworld")

(define-values (bad-w bad-ok?) (restore-world w0 '(edit-tui-session 99 (world))))
(check-false bad-ok?)
(check-true (eq? bad-w w0))

;; 语义状态里不允许出现过程 / box / port / thread / channel / 结构实例。
(define (tree-pure? x)
  (cond
    [(or (number? x) (string? x) (symbol? x) (boolean? x) (char? x) (bytes? x)
         (null? x) (void? x) (eq? x 'tail)) #t]
    [(pair? x) (and (tree-pure? (car x)) (tree-pure? (cdr x)))]
    [(hash? x) (for/and ([(k v) (in-hash x)])
                 (and (tree-pure? k) (tree-pure? v)))]
    [(list? x) (andmap tree-pure? x)]
    [else #f]))

(check-true (tree-pure? sexpr))
