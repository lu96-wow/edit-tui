#lang racket

;;; C-d f：括号内第一个词查询 + 自动锁定；光标离开括号范围自动解锁；
;;; 锁定状态在状态栏显示 doc-lock。

(require rackunit
         racket/string
         "../core/api.rkt"
         "../core/job/api.rkt"
         "../editor/host-api.rkt"
         "../host/event.rkt"
         "../plugins/docs/api.rkt"
         "../plugins/docs/model.rkt"
         "../plugins/docs/bracket-word.rkt"
         "../edit.rkt"
         "fixture.rkt")

;;; ════════════════ 纯括号词提取 ════════════════

(define nested "(outer (inner x) tail)\n")
(define hit-inner (bracket-word-at nested 'text 0 10))
(check-not-false hit-inner)
(check-equal? (bracket-word-word hit-inner) "inner")
(check-equal? (bracket-word-open hit-inner) (cons 0 7))
(check-equal? (bracket-word-close hit-inner) (cons 0 15))

(define hit-outer (bracket-word-at nested 'text 0 2))
(check-not-false hit-outer)
(check-equal? (bracket-word-word hit-outer) "outer")
(check-equal? (bracket-word-open hit-outer) (cons 0 0))

;; 不在括号里 / 括号里没有词 -> #f。
(check-false (bracket-word-at nested 'text 1 0))
(check-false (bracket-word-at "(   )" 'text 0 2))
(check-false (bracket-word-at "()" 'text 0 0))

;; 字符串里的词跳过；Racket / C / 通用文本都能取第一个词。
(check-equal? (bracket-word-word
               (bracket-word-at "( \"str\" foo bar)" 'text 0 4))
              "foo")
(check-equal? (bracket-word-word
               (bracket-word-at "(foo bar)" 'racket 0 2))
              "foo")
(check-equal? (bracket-word-word
               (bracket-word-at "(printf \"x\")" 'c 0 3))
              "printf")

;;; ════════════════ 集成：C-d f + 自动锁 + 状态栏 ════════════════

(define (state-join-lines ps)
  (string-join (docs-state-lines ps) "\n"))

(define-values (ed state0) (make-test-editor))
(define state (state-with-screen state0 (rect 0 0 60 15)))

;; 初始 docs 无锁。
(define-values (s0 _c0 _b0) (render-frame ed state #f))
(define status0 (engine-view-text (editor-engine ed) 2))
(check-false (string-contains? status0 "doc-lock"))

;; 光标放到 fixture 第 3 行 (map add1 xs) 的括号内。
(engine-set-view-cursor! (editor-engine ed) 1 3 #:column 4)
(define s-cd (handle-editor-event ed s0 (key-event (key 'd 'ctrl))))
(define s-f (handle-editor-event ed s-cd (key-event (key 'f))))
(define ps-f (state-plugin-state s-f 'docs))
(check-true (string-contains? (state-join-lines ps-f) "map"))

(define job
  (for/first ([j (in-list (state-pending-jobs s-f))]
              #:when (and (eq? (job-kind j) 'docs)
                          (equal? (job-tag j) '(docs "map"))))
    j))
(check-not-false job)
(define s-doc
  (handle-job-result ed s-f
                     (job-result-event (job-id job) 'docs
                                       '("map" "── 文档 ──" "body map")
                                       (list 'docs "map"))))
(define entry-after (docs-current-entry (state-plugin-state s-doc 'docs)))
(check-true (docs-entry-locked? entry-after))
(check-not-false (docs-entry-auto-lock entry-after))

;; 状态栏显示 doc-lock。
(define-values (s-status _cs _bs) (render-frame ed s-doc #f))
(check-true (string-contains?
             (engine-view-text (editor-engine ed) 2)
             "doc-lock"))

;; 光标在同括号内移动：保持锁定。
(engine-set-view-cursor! (editor-engine ed) 1 3 #:column 7)
(define-values (s-inside _ci _bi) (render-frame ed s-status #f))
(check-true (docs-entry-locked?
             (docs-current-entry (state-plugin-state s-inside 'docs))))

;; 光标移出括号：自动解锁，状态栏去掉 doc-lock。
(engine-set-view-cursor! (editor-engine ed) 1 0 #:column 0)
(define-values (s-out _co _bo) (render-frame ed s-inside #f))
(check-false (docs-entry-locked?
              (docs-current-entry (state-plugin-state s-out 'docs))))
(define status-out (engine-view-text (editor-engine ed) 2))
(check-false (string-contains? status-out "doc-lock"))

(displayln "edit-tui/test/docs-bracket-lock.rkt: ok")
