#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/render/bridge.rkt"
         "../edit-tui/core/api.rkt"
         (only-in "../core/api/buffer.rkt" buffer-string)
         (only-in "../core/api/render.rkt" screen->string))

(define-values (program w0)
  (bootstrap #:initial-text "one\ntwo\nthree\nfour\nfive"
             #:initial-name "track.txt"
             #:initial-path "/tmp/render-track-diff.txt"
             #:screen (rect 0 0 40 12)))
(define caps (make-caps program))

(define (render-check label w rs)
  (define-values (rs* _r _s scr cold?) (world->render-frame w rs))
  (define-values (_rs2 _r2 _s2 full-scr _cold2) (world->render-frame w empty-render-state))
  (check-equal? (screen->string scr) (screen->string full-scr) label)
  (define b (hash-ref (render-state-buffers rs*) editor-doc-id))
  (check-equal? (buffer-string b) (q-doc-text w editor-doc-id) label)
  rs*)

(define w1 w0)
(define rs1 (render-check "initial" w1 empty-render-state))

;; 行内插入
(define-values (wa _u1) (surface-set-point! caps w1 editor-vid 1 1))
(define-values (w2 _fx2) (surface-insert! caps wa editor-vid "X"))
(define rs2 (render-check "insert-in-line" w2 rs1))

;; 行尾换行 + 追加新行
(define-values (wb _u2) (surface-set-point! caps w2 editor-vid 5 4))
(define-values (w3 _fx3) (surface-insert! caps wb editor-vid "\nnew"))
(define rs3 (render-check "append-line" w3 rs2))

;; 文首插入一行
(define-values (wc _u3) (surface-set-point! caps w3 editor-vid 0 0))
(define-values (w4 _fx4) (surface-insert! caps wc editor-vid "Z\n"))
(define rs4 (render-check "insert-line-top" w4 rs3))

;; 删除中间一行
(define-values (w5 _fx5) (surface-replace-lines! caps w4 editor-vid 2 3 '()))
(define rs5 (render-check "delete-middle-line" w5 rs4))

;; 删除最后一行
(define (line-count w) (length (q-doc-lines w editor-doc-id)))
(define last-line (sub1 (line-count w5)))
(define-values (w6 _fx6) (surface-replace-lines! caps w5 editor-vid last-line (line-count w5) '()))
(define rs6 (render-check "delete-last-line" w6 rs5))

;; 整篇替换为多行，再替换为空
(define-values (w7 _fx7) (surface-replace-text! caps w6 editor-vid "a\nb\nc"))
(define rs7 (render-check "replace-text" w7 rs6))
(define-values (w8 _fx8) (surface-replace-text! caps w7 editor-vid ""))
(define rs8 (render-check "empty-text" w8 rs7))

;; 从空文档插入文本
(define-values (wd _u4) (surface-set-point! caps w8 editor-vid 0 0))
(define-values (w9 _fx9) (surface-insert! caps wd editor-vid "fresh"))
(render-check "insert-into-empty" w9 rs8)

(displayln "edit-tui-test/render-track-diff.rkt: ok")
