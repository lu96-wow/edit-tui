#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/action.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/layout.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/plugins/docs-model.rkt"
         "../edit-tui/plugins/docs-bracket.rkt"
         "../edit-tui/plugins/workspace.rkt"
         "../edit-tui/api/workspace.rkt"
         "../edit-tui/lang/racket/parse/codec.rkt"
         (only-in "../edit-tui/lang/racket/api.rkt"
                  workspace-empty workspace-set-doc)
         "../edit-tui/core/api.rkt"
         (only-in "../edit-tui/core/job/api.rkt" job-error))

(define (docs-state-of w)
  (docs-sexpr->state (world-plugin-state w 'docs)))

(define (docs-names w)
  (map docs-entry-name (docs-state-entries (docs-state-of w))))

(define (resize-step caps w)
  (define-values (w* _fx*) (step caps w (list 'resize 60 20)))
  w*)

(define (find-docs-job fx name)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e)
                          (eq? (car e) 'effect)
                          (eq? (cadr e) 'job/submit)
                          (eq? (list-ref e 3) 'docs)
                          (equal? (list-ref e 5) (list 'docs name))))
    e))

;; 用 action 发查询、拿 job id，再喂 canned result。返回 world。
(define (query-with-result caps w name result-lines)
  (define-values (w1 fx1)
    (resolve-action-effects caps w (list (list 'action 'docs/show name))))
  (define je (find-docs-job fx1 name))
  (check-true (and je #t))
  (define jid (list-ref je 2))
  (define-values (w2 _fx2)
    (step caps w1 (list 'job-result jid 'docs result-lines (list 'docs name))))
  w2)

;;; ════════════════ 1. 纯 FIFO / 锁定 / 淘汰模型 ════════════════

(let ()
  (define p0 (empty-docs-state 'docs))
  (define p1 (docs-history-add p0 (list "A" "body A")))
  (define p2 (docs-history-add p1 (list "B" "body B")))
  (define p3 (docs-history-add p2 (list "C" "body C")))
  (check-equal? (map docs-entry-name (docs-state-entries p3)) '("A" "B" "C"))
  (check-equal? (docs-state-name p3) "C")
  (define-values (p3-left changed?) (docs-history-step p3 -1))
  (check-true changed?)
  (check-equal? (docs-state-name p3-left) "B")
  (check-equal? (map docs-entry-name (docs-state-entries p3-left)) '("A" "B" "C"))
  ;; 新文档仍追加队尾，不插当前位置。
  (define p4 (docs-history-add p3-left (list "D" "body D")))
  (check-equal? (map docs-entry-name (docs-state-entries p4)) '("A" "B" "C" "D"))
  ;; 锁定后后台查询仍入队但不切显示。
  (define-values (p4-locked _ok? locked?) (docs-history-toggle-lock p4))
  (check-true locked?)
  (define p4-e (docs-history-add p4-locked (list "E" "body E") #f))
  (check-equal? (map docs-entry-name (docs-state-entries p4-e)) '("A" "B" "C" "D" "E"))
  (check-equal? (docs-state-name p4-e) "D")
  ;; 超限淘汰最旧未锁定项。
  (define p-many
    (for/fold ([p p0]) ([i (in-range 1 (add1 (+ docs-queue-limit 5)))])
      (docs-history-add p (list (format "N~a" i) "x"))))
  (check-equal? (length (docs-state-entries p-many)) docs-queue-limit)
  (check-equal? (docs-entry-name (car (docs-state-entries p-many))) "N6")
  (check-equal? (docs-entry-name (last (docs-state-entries p-many))) "N25")
  ;; 队首锁定不被淘汰。
  (define p-lock-a0 (docs-history-add p0 (list "A" "body A")))
  (define-values (p-lock-a1 _ok2 _l2) (docs-history-toggle-lock p-lock-a0))
  (define p-lock-full
    (for/fold ([p p-lock-a1]) ([i (in-range 1 (add1 (+ docs-queue-limit 5)))])
      (docs-history-add p (list (format "K~a" i) "x"))))
  (check-true (and (member "A" (map docs-entry-name (docs-state-entries p-lock-full))) #t))
  (check-equal? (length (docs-state-entries p-lock-full)) docs-queue-limit))

;;; ════════════════ 2. 本地定义服务（保留换行 / prefix-in / 诊断） ════════════════

(let ()
  (define multi-text
    (string-append "#lang racket\n"
                   "\n"
                   "(define (multi x)\n"
                   "  (let ([y x])\n"
                   "    (+ y 1)))\n"))
  (define-values (_mp w-multi)
    (bootstrap #:initial-text multi-text
               #:initial-name "multi.rkt"
               #:initial-path "/tmp/docs-parity-multi.rkt"
               #:screen (rect 0 0 60 20)))
  (define r
    (docs-service w-multi
                  (list "multi" "/tmp/docs-parity-multi.rkt" editor-doc-id
                        (q-doc-content-version w-multi editor-doc-id)
                        'racket)))
  (check-equal? (car r) "multi")
  (check-true (and (member "── Local definition ──" r) #t))
  (check-true (and (member "(define (multi x)" r) #t))
  (check-true (and (member "  (let ([y x])" r) #t))
  (check-true (and (member "    (+ y 1)))" r) #t))

  ;; prefix-in 后的名字按原名查本地文件定义。
  (define lib "/tmp/docs-parity-lib.rkt")
  (define main "/tmp/docs-parity-main.rkt")
  (define lib-text "#lang racket\n(provide foo)\n(define (foo x) x)\n")
  (define main-text
    "#lang racket\n(require (prefix-in l: \"docs-parity-lib.rkt\"))\n(define y l:foo)\n")
  (define lib-did 99)
  (define ws
    (workspace-set-doc
     (workspace-set-doc workspace-empty lib-did lib lib-text)
     editor-doc-id main main-text))
  (define-values (_pp w-main0)
    (bootstrap #:initial-text main-text
               #:initial-name "docs-parity-main.rkt"
               #:initial-path main
               #:screen (rect 0 0 60 20)))
  (define w-main (world-set-workspace-slice w-main0 ws))
  (define local
    (docs-service w-main
                  (list "l:foo" main editor-doc-id
                        (q-doc-content-version w-main editor-doc-id)
                        'racket)))
  (check-true (and (member "── Local definition ──" local) #t))
  (check-true (and (member "(define (foo x) x)" local) #t))

  ;; 缺上下文诊断。
  (define-values (_np w-missing)
    (bootstrap #:initial-text ""
               #:initial-name "docs-parity-empty.rkt"
               #:initial-path "/tmp/docs-parity-empty.rkt"
               #:screen (rect 0 0 60 20)))
  (define missing
    (docs-service w-missing
                  (list "nope" #f editor-doc-id
                        (q-doc-content-version w-missing editor-doc-id)
                        'racket)))
  (check-true (and (member "── Documentation ──" missing) #t))
  (check-true (and (member "Cannot resolve #lang / require context for current file." missing) #t)))

;;; ════════════════ 3. 插件集成：队列 / 锁定 / 失败回退 / 刷新 ════════════════

(define sample
  (string-append "#lang racket\n"
                 "(define (main xs)\n"
                 "  (map add1 xs))\n"))

(define-values (program w0)
  (bootstrap #:initial-text sample
             #:initial-name "test.rkt"
             #:initial-path "/tmp/docs-parity-test.rkt"
             #:plugins (list workspace-plugin
                             (make-docs-plugin #:pane-id 'docs))
             #:screen (rect 0 0 60 20)))
(define caps (make-caps program))
(define w-base (resize-step caps w0))

(define (doc-lines name) (list name "── Documentation ──" (format "body ~a" name)))

(define sA (query-with-result caps w-base "A" (doc-lines "A")))
(define sB (query-with-result caps sA "B" (doc-lines "B")))
(define sC (query-with-result caps sB "C" (doc-lines "C")))
(check-equal? (docs-names sC) '("A" "B" "C"))
(check-equal? (docs-state-name (docs-state-of sC)) "C")
(check-true (string-contains? (q-view-text sC (q-display-view-id-for sC 'docs 'main)) "body C"))

;; C-d left 切到 B，队列顺序不变。
(define-values (s-cd _fxcd) (step caps sC (list 'key (key 'd 'ctrl))))
(define-values (s-left _fxleft) (step caps s-cd (list 'key (key 'left))))
(check-equal? (docs-state-name (docs-state-of s-left)) "B")
(check-equal? (docs-names s-left) '("A" "B" "C"))

;; 从 B 位置触发 D：追加队尾并显示 D。
(define sD (query-with-result caps s-left "D" (doc-lines "D")))
(check-equal? (docs-names sD) '("A" "B" "C" "D"))
(check-equal? (docs-state-name (docs-state-of sD)) "D")

;; C-d l 锁定 D。
(define-values (s-dl _fxdl) (step caps sD (list 'key (key 'd 'ctrl))))
(define-values (s-lock _fxlock) (step caps s-dl (list 'key (key 'l))))
(check-equal? (q-flash s-lock) "docs: locked")
(check-true (docs-entry-locked? (docs-current-entry (docs-state-of s-lock))))

;; 锁定期间查询 E：入队但不切显示。
(define sE (query-with-result caps s-lock "E" (doc-lines "E")))
(check-equal? (docs-names sE) '("A" "B" "C" "D" "E"))
(check-equal? (docs-state-name (docs-state-of sE)) "D")

;; C-d right 手动切到 E。
(define-values (s-er _fxer) (step caps sE (list 'key (key 'd 'ctrl))))
(define-values (s-right _fxright) (step caps s-er (list 'key (key 'right))))
(check-equal? (docs-state-name (docs-state-of s-right)) "E")

;; 失败结果保持已有内容与队列。
(define ps-before-fail (docs-state-of s-right))
(define lines-before-fail (docs-state-lines ps-before-fail))
(define s-bad
  (query-with-result caps s-right "missing-xyz"
                     (list "missing-xyz" "── Documentation ──"
                           "没有找到这个标识符的库文档。")))
(check-equal? (docs-state-lines (docs-state-of s-bad)) lines-before-fail)
(check-equal? (docs-names s-bad) '("A" "B" "C" "D" "E"))

;; 同名同内容重复查询：不重复入队、不重置 docs 光标、不改 docs view 版本。
(define s-query-e2-start
  (let-values ([(w1 _fx1) (surface-set-point! caps s-bad (q-display-view-id-for s-bad 'docs 'main) 1 0)]) w1))
(define docs-version-before (q-doc-version s-query-e2-start (q-display-doc-id-for s-query-e2-start 'docs 'main)))
(define rev-before (docs-state-content-rev (docs-state-of s-query-e2-start)))
(define sE2 (query-with-result caps s-query-e2-start "E" (doc-lines "E")))
(check-equal? (docs-names sE2) '("A" "B" "C" "D" "E"))
(check-equal? (docs-state-content-rev (docs-state-of sE2)) rev-before)
(check-equal? (q-view-point-line sE2 (q-display-view-id-for sE2 'docs 'main)) 1)
(check-equal? (q-doc-version sE2 (q-display-doc-id-for sE2 'docs 'main)) docs-version-before)

;; C-x d 隐藏 docs 后 M-d 不查询、不提交 job。
(define-values (s-hx _fxhx) (step caps sE2 (list 'key (key 'x 'ctrl))))
(define-values (s-hide _fxhide) (step caps s-hx (list 'key (key 'd))))
(define ps-hidden (world-plugin-state s-hide 'docs))
(define-values (w-hid-top fx-hid-top)
  (resolve-action-effects caps s-hide (list (list 'action 'docs/show "map"))))
(define-values (w-hid-sync _fx-hid-sync) (sync-frame caps w-hid-top))
(check-equal? (world-plugin-state w-hid-sync 'docs) ps-hidden)
(check-equal? (find-docs-job fx-hid-top "map") #f)
;; 重新显示。
(define-values (s-hx2 _fxhx2) (step caps w-hid-sync (list 'key (key 'x 'ctrl))))
(define-values (s-show _fxshow) (step caps s-hx2 (list 'key (key 'd))))
(check-true (world-pane-visible? s-show 'docs))

;;; ════════════════ 4. C-d f：括号词 + 自动锁定 + 状态栏 doc-lock ════════════════

(define-values (s-bp _fx-bp) (surface-set-point! caps s-show editor-vid 2 4))
;; 初始状态栏没有 doc-lock。
(check-false (string-contains? (q-view-text (resize-step caps s-bp) (q-display-view-id-for (resize-step caps s-bp) 'core 'status)) "doc-lock"))
(define-values (s-cd2 _fx-cd2) (step caps s-bp (list 'key (key 'd 'ctrl))))
(define-values (s-f fx-f) (step caps s-cd2 (list 'key (key 'f))))
(define f-job (find-docs-job fx-f "map"))
(check-true (and f-job #t))
(define f-jid (list-ref f-job 2))
(define-values (s-doc _fx-doc)
  (step caps s-f (list 'job-result f-jid 'docs
                       (list "map" "── Documentation ──" "body map")
                       (list 'docs "map"))))
(define cur-after (docs-current-entry (docs-state-of s-doc)))
(check-true (docs-entry-locked? cur-after))
(check-true (and (docs-entry-auto-lock cur-after) #t))
(check-true (string-contains? (q-view-text s-doc (q-display-view-id-for s-doc 'core 'status)) "doc-lock"))

;; 同括号内移动保持锁定。
(define-values (s-in _fx-in) (surface-set-point! caps s-doc editor-vid 2 7))
(define s-in-sync (resize-step caps s-in))
(check-true (docs-entry-locked? (docs-current-entry (docs-state-of s-in-sync))))
(check-true (string-contains? (q-view-text s-in-sync (q-display-view-id-for s-in-sync 'core 'status)) "doc-lock"))

;; 移出括号范围：自动解锁，状态栏去掉 doc-lock。
(define-values (s-out0 _fx-out0) (surface-set-point! caps s-in-sync editor-vid 0 0))
(define s-out (resize-step caps s-out0))
(check-false (docs-entry-locked? (docs-current-entry (docs-state-of s-out))))
(check-false (string-contains? (q-view-text s-out (q-display-view-id-for s-out 'core 'status)) "doc-lock"))

;;; ════════════════ 5. 同名 in-flight 去重 / job error 不永远 loading ════════════════

(let ()
  (define-values (ws0 xs0)
    (bootstrap #:initial-text "int main(void) { return 0; }"
               #:initial-name "dup.c"
               #:initial-path "/tmp/docs-parity-dup.c"
               #:plugins (list (make-docs-plugin #:pane-id 'docs))
               #:screen (rect 0 0 60 20)))
  (define cs0 (make-caps ws0))
  (define ws1 (resize-step cs0 xs0))
  ;; 第一次 docs/show 提交 job。
  (define-values (ws2 fxs2)
    (resolve-action-effects cs0 ws1 (list (list 'action 'docs/show "return"))))
  (define j1 (find-docs-job fxs2 "return"))
  (check-true (and j1 #t))
  ;; 同一名字还在 in-flight 时再次请求：复用旧 request-id，不再提交重复 job。
  (define-values (ws3 fxs3)
    (resolve-action-effects cs0 ws2 (list (list 'action 'docs/show "return"))))
  (check-false (find-docs-job fxs3 "return"))
  (check-equal? (world-plugin-state ws3 'docs) (world-plugin-state ws2 'docs))

  ;; job error：不能把预览永远留在 "(loading…)"。
  (define-values (ws4 _fxs4)
    (step cs0 ws3
          (list 'job-result (list-ref j1 2) 'docs (job-error "boom")
                (list 'docs "return"))))
  (define lines4 (docs-state-lines (docs-state-of ws4)))
  (check-false (member "(loading…)" lines4))
  (check-true (and (member "Doc query failed: boom" lines4) #t)))

;;; ════════════════ 6. 解锁/加锁与 in-flight 文档查询状态一致 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(map add1 xs)\n"
               #:initial-name "lock-race.rkt"
               #:initial-path "/tmp/docs-lock-race.rkt"
               #:plugins (list (make-docs-plugin #:pane-id 'docs))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define wA (query-with-result c w1 "A" (doc-lines "A")))
  (check-equal? (docs-state-name (docs-state-of wA)) "A")

  ;; 锁定 A 后发补全联动查询 B：查询进行中解锁，结果到达后应显示 B。
  (define-values (w-cd _u0) (step c wA (list 'key (key 'd 'ctrl))))
  (define-values (w-lock _u1) (step c w-cd (list 'key (key 'l))))
  (check-true (docs-entry-locked? (docs-current-entry (docs-state-of w-lock))))
  (define-values (w-req1 fx-req1)
    (resolve-action-effects c w-lock (list (list 'action 'docs/show "B" 'follow))))
  (define jb (find-docs-job fx-req1 "B"))
  (check-true (and jb #t))
  (check-equal? (docs-state-name (docs-state-of w-req1)) "A")
  (check-equal? (docs-state-request-name (docs-state-of w-req1)) "B")
  (define-values (w-cd2 _u2) (step c w-req1 (list 'key (key 'd 'ctrl))))
  (define-values (w-unlock _u3) (step c w-cd2 (list 'key (key 'l))))
  (check-false (docs-entry-locked? (docs-current-entry (docs-state-of w-unlock))))
  (define-values (w-gotB _u4)
    (step c w-unlock
          (list 'job-result (list-ref jb 2) 'docs (doc-lines "B") (list 'docs "B"))))
  (check-equal? (docs-state-name (docs-state-of w-gotB)) "B")
  (check-equal? (docs-names w-gotB) '("A" "B"))

  ;; 反向：查询进行中加锁，结果只入队并恢复锁定条目显示。
  (define-values (w-req2 fx-req2)
    (resolve-action-effects c w-gotB (list (list 'action 'docs/show "C" 'follow))))
  (define jc (find-docs-job fx-req2 "C"))
  (check-true (and jc #t))
  (check-equal? (docs-state-name (docs-state-of w-req2)) "C") ; 预览 loading
  (define-values (w-cd3 _u5) (step c w-req2 (list 'key (key 'd 'ctrl))))
  (define-values (w-lock2 _u6) (step c w-cd3 (list 'key (key 'l))))
  (check-true (docs-entry-locked? (docs-current-entry (docs-state-of w-lock2))))
  (define-values (w-gotC _u7)
    (step c w-lock2
          (list 'job-result (list-ref jc 2) 'docs (doc-lines "C") (list 'docs "C"))))
  (check-equal? (docs-state-name (docs-state-of w-gotC)) "B")
  (check-true (docs-entry-locked? (docs-current-entry (docs-state-of w-gotC))))
  (check-equal? (docs-names w-gotC) '("A" "B" "C")))

(displayln "edit-tui-test/docs-parity.rkt: ok")
