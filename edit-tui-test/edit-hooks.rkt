#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/doc.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/plugins/pair.rkt"
         "../edit-tui/core/api.rkt")

(define-values (program w0)
  (bootstrap #:initial-text "" #:initial-name ""
             #:initial-resource? #f
             #:plugins (list pair-plugin)))

(define caps (make-caps program))
(define vid editor-vid)

;; 自动配对：插入 "(" 得到 "()"，光标在括号之间。
(define-values (w1 _unused1) (step caps w0 (list 'key (key #\())))
(check-equal? (q-doc-text w1 editor-doc-id) "()")
(check-equal? (q-view-point w1 vid) (point 0 1))

;; 再输入 ")" 只移动光标，不重复插入。
(define-values (w2 _unused2) (step caps w1 (list 'key (key #\)))))
(check-equal? (q-doc-text w2 editor-doc-id) "()")
(check-equal? (q-view-point w2 vid) (point 0 2))

;; 插入普通字符、撤销、重做。
(define-values (w3 _unused3) (step caps w2 (list 'key (key 'a))))
(check-equal? (q-doc-text w3 editor-doc-id) "()a")
(define-values (w4 _unused4) (step caps w3 (list 'key (key 'z 'ctrl))))
(check-equal? (q-doc-text w4 editor-doc-id) "()")
(define-values (w5 _unused5) (step caps w4 (list 'key (key 'y 'ctrl))))
(check-equal? (q-doc-text w5 editor-doc-id) "()a")

;; 括号中间退格成对删除。
(define-values (w6 _unused6) (surface-set-point! caps w5 vid 0 1))
(define-values (w7 _unused7) (step caps w6 (list 'key (key 'backspace))))
(check-equal? (q-doc-text w7 editor-doc-id) "a")
