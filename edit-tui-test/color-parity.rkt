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
         "../edit-tui/core/face/api.rkt"
         "../edit-tui/host/effects.rkt")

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


;; ── 4. 无 resource 的 scratch：#lang racket 只由 racket-color 写 face ───
;;      （bracket-color 不能再按 text mode 抢写，否则词着色 / 字符前景被覆盖）
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define foo foo)"
               #:initial-name ""
               #:plugins (list bracket-color-plugin racket-color-plugin)
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 fx1) (step caps w0 (list 'resize 80 24)))
  (define w2 (run-headless p w1 (run-effects fx1 (program-service-registry p))))
  (define-values (wp _up) (surface-set-point! caps w2 editor-vid 1 16))
  (define-values (w3 fx3) (surface-insert! caps wp editor-vid " "))
  (define w4 (run-headless p w3 (run-effects fx3 (program-service-registry p))))
  ;; syntax / word / bracket 字符前景仍在，背景深度保持。
  (check-equal? (fg-at w4 editor-vid 1 2) 'syntax-keyword-def)
  (define f-foo (fg-at w4 editor-vid 1 10))
  (check-true (and (symbol? f-foo)
                   (string-prefix? (symbol->string f-foo) "word-color-")
                   #t))
  (check-equal? (fg-at w4 editor-vid 1 0) 'bracket-depth-0-bracket)
  (check-equal? (face-bg (face-at w4 editor-vid 1 10)) 'bracket-depth-0))

;; ── 5. 显式 text 资源（.txt）首行 #lang racket 不被 racket-color 接管 ──
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define foo foo)"
               #:initial-name "a.txt"
               #:initial-path "/tmp/edit-test-color.txt"
               #:plugins (list bracket-color-plugin racket-color-plugin)
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 fx1) (step caps w0 (list 'resize 80 24)))
  (define w2 (run-headless p w1 (run-effects fx1 (program-service-registry p))))
  ;; 仍是 text writer：只有通用 word / bracket 角色，不被 Racket syntax 覆盖。
  (define f-def (fg-at w2 editor-vid 1 2))
  (check-true (and (symbol? f-def)
                   (string-prefix? (symbol->string f-def) "word-color-")
                   #t))
  (check-false (eq? f-def 'syntax-keyword-def))
  (define f-foo (fg-at w2 editor-vid 1 10))
  (check-true (and (symbol? f-foo)
                   (string-prefix? (symbol->string f-foo) "word-color-")
                   #t))
  (check-equal? (fg-at w2 editor-vid 1 0) 'bracket-depth-0-bracket))

;; ── 6. 任意文本独立同词着色：不依赖 #lang racket，光标所在词抑制 ────
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "(hello world hello)"
               #:initial-name "note.txt"
               #:initial-path "/tmp/edit-test-color-note.txt"
               #:plugins (list bracket-color-plugin racket-color-plugin)
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 fx1) (step caps w0 (list 'resize 80 24)))
  (define w2 (run-headless p w1 (run-effects fx1 (program-service-registry p))))
  ;; 初始光标在 col0 '('，不在词上：两个 hello 同色，world 也有词色。
  (define h1 (fg-at w2 editor-vid 0 1))
  (define h2 (fg-at w2 editor-vid 0 15))
  (define wd (fg-at w2 editor-vid 0 8))
  (check-true (and (symbol? h1)
                   (string-prefix? (symbol->string h1) "word-color-")
                   #t))
  (check-equal? h1 h2)
  (check-true (and (symbol? wd)
                   (string-prefix? (symbol->string wd) "word-color-")
                   #t))
  ;; 光标进入第一个 hello：该词被抑制，另一个 hello 仍有词色。
  (define-values (wp _up) (surface-set-point! caps w2 editor-vid 0 3))
  (define-values (w3 fx3) (step caps wp (list 'resize 80 24)))
  (define w4 (run-headless p w3 (run-effects fx3 (program-service-registry p))))
  (check-false (fg-at w4 editor-vid 0 1))
  (check-equal? (fg-at w4 editor-vid 0 15) h1)
  ;; 编辑后通用词色仍保持（异步 delta/full 合成不被清空）。
  (define-values (w5 fx5) (surface-insert! caps w4 editor-vid "!"))
  (define w6 (run-headless p w5 (run-effects fx5 (program-service-registry p))))
  (check-equal? (fg-at w6 editor-vid 0 15) h1)
  (check-equal? (face-bg (face-at w6 editor-vid 0 8)) 'bracket-depth-0))
