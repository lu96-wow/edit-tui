#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/doc.rkt"
         "../edit-tui/core/model/view.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/api.rkt")

(define (fresh #:text text #:name [name "a.txt"])
  (define-values (p w)
    (bootstrap #:initial-text text #:initial-name name
               #:initial-path "/tmp/edit-test-replace.txt"
               #:screen (rect 0 0 60 15)))
  (values (make-caps p) w))

(define (type-text caps w str)
  (for/fold ([w w]) ([c (in-string str)])
    (define-values (w* _u1) (step caps w (list 'key (key c))))
    w*))

(define (send keys caps w)
  (for/fold ([w w]) ([k (in-list keys)])
    (define-values (w* _u2) (step caps w (list 'key k)))
    w*))

(define (ck name . mods) (apply key name mods))

;; ── 1. substring 替换：全部替换、undo、递归不扩散 ───────────────────
(let ()
  (define original "xs one xs two\n")
  (define-values (caps w0) (fresh #:text original))
  (define-values (w1 _u3)
    (surface-select! caps w0 editor-vid
                     (selections-one (selection (point 0 0) (point 0 2)))))
  (define w2 (send (list (ck 'x 'ctrl) (ck 'c) (ck 's)) caps w1))
  (define seed (q-input-seed w2))
  (check-equal? (input-state-kind seed) 'replace-global)
  (check-true (string-contains? (input-state-prompt seed) "Replace substring \"xs\" with: "))
  (define w3 (type-text caps w2 "ys"))
  (define w4 (send (list (ck 'enter)) caps w3))
  (check-equal? (q-view-text w4 editor-vid) "ys one ys two\n")
  (check-equal? (q-flash w4) "replaced 2 occurrences")
  (define w5 (send (list (ck 'z 'ctrl)) caps w4))
  (check-equal? (q-view-text w5 editor-vid) original))

;; 目标包含源字符串时只替换原匹配（不递归）。
(let ()
  (define original "xs one xs two\n")
  (define-values (caps w0) (fresh #:text original))
  (define-values (w1 _u4)
    (surface-select! caps w0 editor-vid
                     (selections-one (selection (point 0 0) (point 0 2)))))
  (define w2 (send (list (ck 'x 'ctrl) (ck 'c) (ck 's)) caps w1))
  (define w3 (type-text caps w2 "xsy"))
  (define w4 (send (list (ck 'enter)) caps w3))
  (check-equal? (q-view-text w4 editor-vid) "xsy one xsy two\n"))

;; 目标为空：删除全部匹配。
(let ()
  (define-values (caps w0) (fresh #:text "a-b-a-b"))
  (define-values (w1 _u5)
    (surface-select! caps w0 editor-vid
                     (selections-one (selection (point 0 0) (point 0 1)))))
  (define w2 (send (list (ck 'x 'ctrl) (ck 'c) (ck 's)) caps w1))
  (define w3 (send (list (ck 'enter)) caps w2))
  (check-equal? (q-view-text w3 editor-vid) "-b--b"))

;; ── 2. 完整 word 替换：define 不命中 define-value ──────────────────
(let ()
  (define-values (caps w0) (fresh #:text "define define-value\n" #:name "defs.rkt"))
  (define-values (w1 _u6)
    (surface-select! caps w0 editor-vid
                     (selections-one (selection (point 0 0) (point 0 6)))))
  (define w2 (send (list (ck 'x 'ctrl) (ck 'c) (ck 'f)) caps w1))
  (check-equal? (input-state-kind (q-input-seed w2)) 'replace-global)
  (check-true (string-contains? (input-state-prompt (q-input-seed w2))
                                "Replace word \"define\" with: "))
  (define w3 (type-text caps w2 "definition"))
  (define w4 (send (list (ck 'enter)) caps w3))
  (check-equal? (q-view-text w4 editor-vid) "definition define-value\n")
  (check-equal? (q-flash w4) "replaced 1 occurrence"))

;; ── 3. 边界：source == target / 无选区 ────────────────────────────
(let ()
  (define-values (caps w0) (fresh #:text "xs\n"))
  (define-values (w1 _u7)
    (surface-select! caps w0 editor-vid
                     (selections-one (selection (point 0 0) (point 0 2)))))
  (define w2 (send (list (ck 'x 'ctrl) (ck 'c) (ck 's)) caps w1))
  (define w3 (type-text caps w2 "xs"))
  (define w4 (send (list (ck 'enter)) caps w3))
  (check-equal? (q-view-text w4 editor-vid) "xs\n")
  (check-true (string-contains? (q-flash w4) "source and target are the same"))

  ;; 无选区：不打开输入栏。
  (define-values (w5 _u8) (surface-set-point! caps w4 editor-vid 0 0))
  (define w6 (send (list (ck 'x 'ctrl) (ck 'c) (ck 's)) caps w5))
  (check-false (q-modal w6))
  (check-true (string-contains? (q-flash w6) "no selection")))

;; ── 4. find：提示、匹配计数、前后移动、空 query ────────────────────
(let ()
  (define-values (caps w0) (fresh #:text "xs one xs two\n"))
  (define w1 (send (list (ck 'x 'ctrl) (ck 'f)) caps w0))
  (check-equal? (input-state-kind (q-input-seed w1)) 'find)
  (check-equal? (input-state-prompt (q-input-seed w1)) "Find: ")
  (define w2 (type-text caps w1 "xs"))
  (define w3 (send (list (ck 'enter)) caps w2))
  (check-false (q-modal w3))
  (check-equal? (q-flash w3) "find 1/2")
  (define w4 (send (list (ck 'right 'ctrl)) caps w3))
  (check-equal? (q-flash w4) "find 2/2")
  (define w5 (send (list (ck 'left 'ctrl)) caps w4))
  (check-equal? (q-flash w5) "find 1/2")
  (define w6 (type-text caps w5 "zzz"))
  (define w7 (send (list (ck 'x 'ctrl) (ck 'f)) caps w6))
  ;; prefilled 上次 query；清空后提交 -> empty query flash。
  (define w8 (send (list (ck 'backspace) (ck 'backspace) (ck 'backspace)) caps w7))
  (define w9 (send (list (ck 'enter)) caps w8))
  (check-equal? (q-flash w9) "find: empty query"))
