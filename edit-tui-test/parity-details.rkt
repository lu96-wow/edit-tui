#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/mode.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/session.rkt"
         (only-in "../edit-tui/core/ops/workflow.rkt" open-file!)
         "../edit-tui/core/ops/projection.rkt"
         "../edit-tui/core/ops/action.rkt"
         "../edit-tui/core/ops/hook.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/layout/api.rkt"
         (prefix-in p: "../edit-tui/core/pane/api.rkt"))

;; ── 1. 输入栏：键位与 prompt / input face ──────────────────────────
(let ()
  (define-values (program w0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps program))
  (define-values (w1 _fx1) (find-open-prompt w0 caps))
  (check-equal? (q-modal w1) 'input)
  ;; 输入 abc
  (define-values (w2 _u1) (step caps w1 (list 'key (key 'a))))
  (define-values (w3 _u2) (step caps w2 (list 'key (key 'b))))
  (define-values (w4 _u3) (step caps w3 (list 'key (key 'c))))
  ;; step 每次 key 后已 sync 投影；resize 按旧行为会关闭输入栏，这里不再发。
  (define w5 w4)
  (check-equal? (q-view-text w5 (q-display-view-id-for w5 'core 'input)) "Find: abc")
  (check-equal? (q-view-face-at w5 (q-display-view-id-for w5 'core 'input) 0 0) 'input-prompt)
  (check-equal? (q-view-face-at w5 (q-display-view-id-for w5 'core 'input) 0 6) 'input)
  (check-equal? (q-view-point-column w5 (q-display-view-id-for w5 'core 'input)) 9)
  ;; C-b 左移、C-h 行首、C-t 行尾
  (define-values (w6 _u5) (step caps w5 (list 'key (key 'b 'ctrl))))
  (check-equal? (q-view-point-column w6 (q-display-view-id-for w6 'core 'input)) 8)
  (define-values (w7 _u6) (step caps w6 (list 'key (key 'h 'ctrl))))
  (check-equal? (q-view-point-column w7 (q-display-view-id-for w7 'core 'input)) 6)
  (define-values (w8 _u7) (step caps w7 (list 'key (key 't 'ctrl))))
  (check-equal? (q-view-point-column w8 (q-display-view-id-for w8 'core 'input)) 9)
  ;; C-g 取消
  (define-values (w9 _u8) (step caps w8 (list 'key (key 'g 'ctrl))))
  (check-false (q-modal w9))
  (check-equal? (q-flash w9) "input cancelled"))

;; ── 2. placement 鼠标点击 editor 直接放入 ───────────────────────────
(let ()
  (define-values (program w0)
    (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps program))
  (define-values (wo fx-open) (open-file! caps w0 "/tmp/edit-test-place.txt"))
  (define req (caddr (for/first ([e (in-list fx-open)]
                                 #:when (and (eq? (car e) 'effect)
                                             (eq? (cadr e) 'fs/read)))
                        e)))
  (define-values (w1 _u9) (step caps wo (list 'io-result req #t "hello")))
  (define vid (placement-view-id w1))
  (check-true (and vid #t))
  (define r (q-content-rect w1))
  (check-true (and r #t))
  (define-values (w2 _u10) (step caps w1 (list 'mouse 'press (rect-y r) (rect-x r))))
  (check-false (q-modal w2))
  (define pane (q-layout-pane w2 'editor))
  (check-true (and (memv vid (p:pane-views pane)) #t)))

;; ── 3. docs face 对齐 theme ────────────────────────────────────────
(let ()
  (define-values (program w0)
    (bootstrap #:initial-text "#lang racket\n(define (foo x) x)\n"
               #:initial-name "a.rkt"
               #:plugins (list (make-docs-plugin #:pane-id 'docs))
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps program))
  (define-values (w1 _fx1)
    (resolve-action-effects caps w0 (list (list 'action 'docs/show "foo"))))
  (define-values (w1s _fx1s) (sync-frame caps w1))
  (define text (q-view-text w1s (q-display-view-id-for w1s 'docs 'main)))
  (check-true (string-contains? text "foo"))
  (check-equal? (q-view-face-at w1s (q-display-view-id-for w1s 'docs 'main) 0 0) 'docs-title)
  (define lines (string-split text "\n" #:trim? #f))
  (define sep-line
    (for/first ([l (in-list lines)] [i (in-naturals)]
                #:when (string-prefix? l "── Local definition ──"))
      i))
  (check-true (and sep-line #t))
  (check-equal? (q-view-face-at w1s (q-display-view-id-for w1s 'docs 'main) sep-line 0) 'docs-dim))

;; ── 4. error severity 大写格式 ────────────────────────────────────
(let ()
  (define-values (program w0)
    (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
               #:screen (rect 0 0 60 20)))
  (define w1 (record-error/flash w0 'hook 'demo 'frame "boom"))
  (define w2 (world-sync-projections! w1))
  (check-true (string-contains? (q-view-text w2 (q-display-view-id-for w2 'core 'errors)) "[ERROR]"))
  (check-false (string-contains? (q-view-text w2 (q-display-view-id-for w2 'core 'errors)) "[error]")))

;; ── 5. mode 判定补齐旧行为 ─────────────────────────────────────────
(check-equal? (doc-mode-for "x.rkt" "") 'racket)
(check-equal? (doc-mode-for "x.rktl" "") 'racket)
(check-equal? (doc-mode-for "x.scrbl" "") 'racket)
(check-equal? (doc-mode-for #f "#lang racket\n") 'racket)
(check-equal? (doc-mode-for "x.c" "") 'c)
(check-equal? (doc-mode-for "x.h" "") 'c)
(check-equal? (doc-mode-for #f "#include <stdio.h>\n") 'c)
(check-equal? (doc-mode-for "x.txt" "") 'text)
