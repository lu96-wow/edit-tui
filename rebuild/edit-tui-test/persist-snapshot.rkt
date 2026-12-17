#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/model/world.rkt"
         "../edit-tui/model/query.rkt"
         "../edit-tui/model/program.rkt"
         "../edit-tui/ops/step.rkt"
         "../edit-tui/persist/snapshot.rkt"
         "../edit-tui/core/api.rkt")

(define-values (program w0)
  (bootstrap #:initial-text "abc" #:initial-name "a.txt"
             #:initial-path "/tmp/a.txt" #:initial-resource? #t))
(define caps (make-caps program))
(define-values (w1 _unused1) (step caps w0 (list 'key (key 'x))))
(define-values (w2 _unused2) (step caps w1 (list 'resize 60 20)))

(define data (snapshot-world w2))
(define-values (w3 ok?) (restore-world w0 data))
(check-true ok?)
(check-equal? (q-doc-text w3 1) "xabc")
(check-equal? (q-view-width w3 editor-vid) (q-view-width w2 editor-vid))
(check-equal? (world->sexpr w2) (world->sexpr w3))

;; 损坏数据 / 旧 schema 不修改原 world。
(define-values (w4 ok4?) (restore-world w0 '(edit-tui-session 0 (world))))
(check-false ok4?)
(check-true (eq? w4 w0))
(define-values (w5 ok5?) (restore-world w0 '(bogus)))
(check-false ok5?)
(check-true (eq? w5 w0))
