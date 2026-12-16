#lang racket

;;; docs FIFO 队列：导航不重排、新文档追加到队尾、超限淘汰队首、锁定、
;;; 查询失败保持已有内容、C-d w 查当前词。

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

;;; ════════════════ 纯队列模型 ════════════════

(define (names ps)
  (map docs-entry-name (docs-state-entries ps)))

(define p0 (empty-docs-state 7 'docs))
(define p1 (docs-history-add p0 (list "A" "body A")))
(define p2 (docs-history-add p1 (list "B" "body B")))
(define p3 (docs-history-add p2 (list "C" "body C")))
(check-equal? (names p3) '("A" "B" "C"))
(check-equal? (docs-state-name p3) "C")

;; 导航只改当前位置，不改变队列顺序。
(define-values (p3-prev changed?) (docs-history-step p3 -1))
(check-true changed?)
(check-equal? (docs-state-name p3-prev) "B")
(check-equal? (names p3-prev) '("A" "B" "C"))
(define-values (p3-prev2 _) (docs-history-step p3-prev -1))
(check-equal? (docs-state-name p3-prev2) "A")

;; 导航后新文档仍然追加到队尾。
(define p4 (docs-history-add p3-prev2 (list "D" "body D")))
(check-equal? (names p4) '("A" "B" "C" "D"))
(check-equal? (docs-state-name p4) "D")

;; 锁定当前文档后，后台查询仍入队但不切走当前显示。
(define-values (p4-locked lock-ok? locked?) (docs-history-toggle-lock p4))
(check-true lock-ok?)
(check-true locked?)
(define p4-e (docs-history-add p4-locked (list "E" "body E") #f))
(check-equal? (names p4-e) '("A" "B" "C" "D" "E"))
(check-equal? (docs-state-name p4-e) "D")

;; 超限淘汰最前面的未锁定条目；锁定条目不淘汰。
(define p-many
  (for/fold ([p p0]) ([i (in-range 1 (add1 (+ docs-queue-limit 5)))])
    (docs-history-add p (list (format "N~a" i) "x"))))
(check-equal? (length (docs-state-entries p-many)) docs-queue-limit)
(check-equal? (car (names p-many)) "N6")
(check-equal? (last (names p-many)) "N25")

(define p-lock-front
  (for/fold ([p p1]) ([i (in-range 1 (add1 docs-queue-limit))])
    (docs-history-add p (list (format "M~a" i) "x"))))
;; p1 的 A 在队首，加满后再加一个新条目，A 锁定应保留。
(define-values (p-lock-front* _ok _locked)
  (docs-history-toggle-lock p-lock-front))
;; 当前是最后一个条目；把 A 改成锁定并重新定位到 A 比较麻烦，
;; 直接用 entries 上锁定首条目的场景：先添加 A 后立刻锁 A。
(define p-lock-a0 (docs-history-add p0 (list "A" "body A")))
(define-values (p-lock-a1 _ok2 _l2) (docs-history-toggle-lock p-lock-a0))
(define p-lock-full
  (for/fold ([p p-lock-a1]) ([i (in-range 1 (add1 (+ docs-queue-limit 5)))])
    (docs-history-add p (list (format "K~a" i) "x"))))
(check-true (and (member "A" (names p-lock-full)) #t))
(check-equal? (length (names p-lock-full)) docs-queue-limit)
(check-equal? (last (names p-lock-full)) "K25")

;;; ════════════════ 集成：按键 / job 结果 / 失败回退 / C-d w ════════════════

(define-values (ed state0) (make-test-editor))
(define state (state-with-screen state0 (rect 0 0 60 15)))

(define (complete-docs-job ed state name result)
  (define job
    (for/first ([j (in-list (state-pending-jobs state))]
                #:when (and (eq? (job-kind j) 'docs)
                            (equal? (job-tag j) (list 'docs name))))
      j))
  (check-not-false job)
  (handle-job-result ed state
                     (job-result-event (job-id job) 'docs result
                                       (list 'docs name))))

(define (query-doc-state ed state name lines)
  (define ps0 (state-plugin-state state 'docs))
  (define-values (state1 ps1 _actions)
    (docs-show-name! ed state ps0 name))
  (define state2 (state-set-plugin-state state1 'docs ps1))
  (complete-docs-job ed state2 name lines))

(define (doc-lines name)
  (list name "── 文档 ──" (format "body ~a" name)))

(define sA (query-doc-state ed state "A" (doc-lines "A")))
(define sB (query-doc-state ed sA "B" (doc-lines "B")))
(define sC (query-doc-state ed sB "C" (doc-lines "C")))
(check-equal? (names (state-plugin-state sC 'docs)) '("A" "B" "C"))
(check-equal? (docs-state-name (state-plugin-state sC 'docs)) "C")

;; C-d left 切到 B。
(define s-cd (handle-editor-event ed sC (key-event (key 'd 'ctrl))))
(check-equal? (state-pending s-cd) (list (key 'd 'ctrl)))
(define s-left (handle-editor-event ed s-cd (key-event (key 'left))))
(check-equal? (docs-state-name (state-plugin-state s-left 'docs)) "B")

;; 从 B 位置触发 D：D 追加到队尾，不插到当前位置后面。
(define sD (query-doc-state ed s-left "D" (doc-lines "D")))
(check-equal? (names (state-plugin-state sD 'docs)) '("A" "B" "C" "D"))
(check-equal? (docs-state-name (state-plugin-state sD 'docs)) "D")

;; C-d l 锁定 D。
(define s-cdl1 (handle-editor-event ed sD (key-event (key 'd 'ctrl))))
(define s-lock (handle-editor-event ed s-cdl1 (key-event (key 'l))))
(check-equal? (state-flash s-lock) "docs: locked")
(check-true (docs-entry-locked?
             (docs-current-entry (state-plugin-state s-lock 'docs))))

;; 锁定期间触发 E：E 仍追加到队尾，但当前显示保持 D。
(define sE (query-doc-state ed s-lock "E" (doc-lines "E")))
(check-equal? (names (state-plugin-state sE 'docs)) '("A" "B" "C" "D" "E"))
(check-equal? (docs-state-name (state-plugin-state sE 'docs)) "D")

;; C-d right 可以手动切到 E。
(define s-cdr1 (handle-editor-event ed sE (key-event (key 'd 'ctrl))))
(define s-right (handle-editor-event ed s-cdr1 (key-event (key 'right))))
(check-equal? (docs-state-name (state-plugin-state s-right 'docs)) "E")

;; 查询失败时保持已有内容，不覆盖成“没找到”。
(define ps-before-fail (state-plugin-state s-right 'docs))
(define lines-before-fail (docs-state-lines ps-before-fail))
(define s-bad0
  (let ([ps (state-plugin-state s-right 'docs)])
    (define-values (st ps1 _a) (docs-show-name! ed s-right ps "missing-xyz"))
    (state-set-plugin-state st 'docs ps1)))
(define s-bad
  (complete-docs-job ed s-bad0 "missing-xyz"
                     (list "missing-xyz" "── 文档 ──"
                           "没有找到这个标识符的库文档。")))
(check-equal? (docs-state-lines (state-plugin-state s-bad 'docs))
              lines-before-fail)
(check-equal? (names (state-plugin-state s-bad 'docs))
              '("A" "B" "C" "D" "E"))

;; C-d w 查询当前光标词（fixture 第 3 行的 map）。
(engine-set-view-cursor! (editor-engine ed) 1 3 #:column 4)
(define s-point s-bad)
(define s-cdw0 (handle-editor-event ed s-point (key-event (key 'd 'ctrl))))
(define s-cdw (handle-editor-event ed s-cdw0 (key-event (key 'w))))
(check-true (string-contains?
             (string-join (docs-state-lines (state-plugin-state s-cdw 'docs))
                          "\n")
             "map"))
(check-true
 (for/or ([j (in-list (state-pending-jobs s-cdw))])
   (and (eq? (job-kind j) 'docs)
        (equal? (job-tag j) '(docs "map")))))

(displayln "edit-tui/test/docs-queue.rkt: ok")
