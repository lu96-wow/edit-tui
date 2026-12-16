#lang racket

;;; docs 内容未变化时不重复刷新：
;;;   · sync-docs! 只在 content-rev 前进时写 view
;;;   · 同名同内容查询不重复入队、不重置滚动、不改 docs view 版本

(require rackunit
         racket/string
         "../core/api.rkt"
         "../core/job/api.rkt"
         "../editor/host-api.rkt"
         "../host/event.rkt"
         "../plugins/docs/api.rkt"
         "../plugins/docs/model.rkt"
         "../edit.rkt"
         "fixture.rkt")

(define-values (ed state0) (make-test-editor))
(define s0 (state-with-screen state0 (rect 0 0 60 15)))

;; 第一帧把 docs 初始内容同步进 view。
(define-values (s1 _c1 _b1) (render-frame ed s0 #f))
(define ps1 (state-plugin-state s1 'docs))
(check-equal? (docs-state-synced-rev ps1) (docs-state-content-rev ps1))
(define docs-v0 (engine-doc-version (editor-engine ed) 7))

;; 内容未变时再 sync：插件状态原样返回（同一个 ps 值），view 版本不变。
(define s2 (run-plugin-syncs ed s1))
(check-eq? (state-plugin-state s2 'docs) ps1)
(define-values (s3 _c3 _b3) (render-frame ed s2 #f))
(check-eq? (engine-doc-version (editor-engine ed) 7) docs-v0)

;; 完成一次查询，得到内容 foo。
(define (query-and-complete state name lines)
  (define ps0 (state-plugin-state state 'docs))
  (define-values (state1 ps1* _a) (docs-show-name! ed state ps0 name))
  (define state2 (state-set-plugin-state state1 'docs ps1*))
  (define job
    (for/first ([j (in-list (state-pending-jobs state2))]
                #:when (and (eq? (job-kind j) 'docs)
                            (equal? (job-tag j) (list 'docs name))))
      j))
  (check-not-false job)
  (handle-job-result ed state2
                     (job-result-event (job-id job) 'docs lines
                                       (list 'docs name))))

(define foo-lines '("foo" "── 文档 ──" "body foo"))
(define s4 (query-and-complete s3 "foo" foo-lines))
(check-equal? (length (docs-state-entries (state-plugin-state s4 'docs))) 1)
(define-values (s5 _c5 _b5) (render-frame ed s4 #f))
(define ps-before (state-plugin-state s5 'docs))
(define rev-before (docs-state-content-rev ps-before))
(define docs-v-before (engine-doc-version (editor-engine ed) 7))

;; 把 docs 视图光标滚到第 1 行，模拟用户翻阅。
(engine-set-view-cursor! (editor-engine ed) 7 1 #:column 0)

;; 同名同内容再查询一次：不应预览闪烁、不应重复入队、不应重置光标。
(define s6 (query-and-complete s5 "foo" foo-lines))
(define ps-after (state-plugin-state s6 'docs))
(check-equal? (length (docs-state-entries ps-after)) 1)
(check-equal? (docs-state-content-rev ps-after) rev-before)
(check-equal? (docs-state-lines ps-after) foo-lines)
(check-equal? (editor-view-point-line ed 7) 1)
(define-values (s7 _c7 _b7) (render-frame ed s6 #f))
(check-eq? (engine-doc-version (editor-engine ed) 7) docs-v-before)

(displayln "edit-tui/test/docs-refresh.rkt: ok")
