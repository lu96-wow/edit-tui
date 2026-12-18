#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/plugins/racket-color.rkt"
         "../edit-tui/plugins/c-color.rkt"
         "../edit-tui/plugins/bracket-color.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/face/api.rkt")

(define (face-at w vid line col) (q-view-face-at w vid line col))
(define (fg-at w vid line col)
  (define f (face-at w vid line col))
  (and (face? f) (face-fg f)))

;; ── 1. Racket: syntax + bracket 合成，bracket-color 不覆盖；focus suppress ──
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define foo foo)\n"
               #:initial-name "a.rkt"
               #:plugins (list racket-color-plugin bracket-color-plugin)
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))

  ;; define 仍有 syntax keyword face，且有括号深度背景（没被 generic bracket 覆盖）。
  (define f-def (face-at w1 editor-vid 1 2))
  (check-true (face? f-def))
  (check-equal? (face-fg f-def) 'syntax-keyword-def)
  (check-equal? (face-bg f-def) 'bracket-depth-0)

  ;; 光标不在 foo 上时，foo 有 word-color。
  (define f-foo (face-at w1 editor-vid 1 8))
  (check-true (face? f-foo))
  (check-true (symbol? (face-fg f-foo)))

  ;; 光标移到第一个 foo：word-color 被抑制。
  (define-values (w2 _u1) (surface-set-point! caps w1 editor-vid 1 8))
  (define-values (w3 _fx3) (step caps w2 (list 'resize 80 24)))
  (check-false (fg-at w3 editor-vid 1 8))

  ;; 光标在 '(' 上：当前括号 + 配对括号 hightlight match role。
  (define-values (w4 _u2) (surface-set-point! caps w3 editor-vid 1 0))
  (define-values (w5 _fx5) (step caps w4 (list 'resize 80 24)))
  (check-equal? (fg-at w5 editor-vid 1 0) 'bracket-depth-0-match)
  (check-equal? (fg-at w5 editor-vid 1 15) 'bracket-depth-0-match))

;; ── 2. C: syntax + 通用括号合成；bracket-color 不覆盖 C ──────────────
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "int main() { return 0; }"
               #:initial-name "t.c"
               #:initial-path "/tmp/edit-test-color.c"
               #:plugins (list c-color-plugin bracket-color-plugin)
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))
  ;; int -> syntax-type（不是被 bracket-color 清成空）
  (check-equal? (fg-at w1 editor-vid 0 0) 'syntax-type)
  ;; 括号内容带 depth 背景；光标在 '(' 上时 match。
  (define-values (w2 _u3) (surface-set-point! caps w1 editor-vid 0 9))
  (define-values (w3 _fx3) (step caps w2 (list 'resize 80 24)))
  (check-equal? (fg-at w3 editor-vid 0 9) 'bracket-depth-0-match))

;; ── 3. 通用 text mode bracket-color：focus 改变时 match 更新 ──────────
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "(a) z"
               #:initial-name "t.txt"
               #:plugins (list bracket-color-plugin)
               #:screen (rect 0 0 40 10)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 40 10)))
  ;; 初始光标在 col0 '('：match。
  (check-equal? (fg-at w1 editor-vid 0 0) 'bracket-depth-0-match)
  (check-equal? (fg-at w1 editor-vid 0 2) 'bracket-depth-0-match)
  ;; 光标移到 col1 'a'：取消 match。
  (define-values (w2 _u4) (surface-set-point! caps w1 editor-vid 0 4))
  (define-values (w3 _fx3) (step caps w2 (list 'resize 40 10)))
  (check-equal? (fg-at w3 editor-vid 0 0) 'bracket-depth-0-bracket)
  (check-equal? (fg-at w3 editor-vid 0 2) 'bracket-depth-0-bracket))
