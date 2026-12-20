#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/overlay.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/runtime.rkt"
         "../edit-tui/core/ops/action.rkt"
         "../edit-tui/render/bridge.rkt"
         "../edit-tui/plugins/completion.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/plugins/docs-model.rkt"
         "../edit-tui/plugins/workspace.rkt"
         "../edit-tui/core/api.rkt")

(define (resize-step caps w)
  (define-values (w* _fx*) (step caps w (list 'resize 60 20)))
  w*)

(define (find-job fx kind)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e)
                          (eq? (car e) 'effect)
                          (eq? (cadr e) 'job/submit)
                          (eq? (list-ref e 3) kind)))
    e))

(define (find-timer fx)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e)
                          (eq? (car e) 'effect)
                          (eq? (cadr e) 'timer/schedule)))
    e))

(define (no-timer? fx)
  (not (for/or ([e (in-list fx)])
         (and (pair? e) (eq? (car e) 'effect)
              (eq? (cadr e) 'timer/schedule)))))

(define (cstate-of w)
  (world-plugin-state w 'completion))

(define (get-overlays caps w)
  (define-values (_w ovs) (run-plugin-overlays caps w))
  ovs)

;;; ════════════════ 1. 手动 C-o / 弹窗几何 / docs 联动 / 接受与 suppress ════════════════

(define text
  (string-append "#lang racket\n"
                 "(define (main xs)\n"
                 "  (ma add1 xs))\n"))

(define-values (program w0)
  (bootstrap #:initial-text text
             #:initial-name "test.rkt"
             #:initial-path "/tmp/completion-parity.rkt"
             #:plugins (list workspace-plugin
                             (make-docs-plugin #:pane-id 'docs)
                             (make-completion-plugin))
             #:screen (rect 0 0 60 20)))
(define caps (make-caps program))
(define w-sync (resize-step caps w0))

(define-values (w-pt _fx-pt) (surface-set-point! caps w-sync editor-vid 2 5))
(define-values (w-man fx-man) (step caps w-pt (list 'key (key 'o 'ctrl))))
(define cs-man (cstate-of w-man))
(check-true (completion-plugin-state? cs-man))
(check-true (completion-state-open? cs-man))
(check-true (and (member "main" (completion-state-candidates cs-man)) #t))
(define comp-job (find-job fx-man 'completion))
(check-true (and comp-job #t))

;; overlay 存在且限制在 editor 内容区内。
(define content (q-content-rect w-man))
(define ovs (get-overlays caps w-man))
(check-equal? (length ovs) 1)
(define ov-rect (editor-overlay-rect (car ovs)))
(check-true (>= (rect-x ov-rect) (rect-x content)))
(check-true (<= (rect-right ov-rect) (rect-right content)))
(check-true (>= (rect-y ov-rect) (rect-y content)))
(check-true (<= (rect-bottom ov-rect) (rect-bottom content)))

;; docs 已跟随当前选中候选（本地 rank 首个，即 prefix 本身 "ma"）更新。
(check-equal? (docs-state-name (docs-sexpr->state (world-plugin-state w-man 'docs)))
              (car (completion-state-candidates (cstate-of w-man))))

;; 完整 job 结果更新候选（含更多候选），并把 docs 联动到选中项。
(define cjid (list-ref comp-job 2))
(define-values (w-res _fx-res)
  (step caps w-man
        (list 'job-result cjid 'completion
              (list "main" "main-extra" "map")
              (list 'completion (q-doc-version w-man editor-doc-id)))))
(define cs-res (cstate-of w-res))
(check-equal? (completion-state-candidates cs-res) '("main" "main-extra" "map"))
(check-equal? (completion-state-index cs-res) 0)
(check-true (completion-state-open? cs-res))
(check-true (string-contains? (q-view-text w-res (q-display-view-id-for w-res 'docs 'main)) "main"))

;; Down 移动选中项 -> docs 跟着变。
(define-values (w-down _fx-down) (step caps w-res (list 'key (key 'down))))
(check-equal? (completion-state-index (cstate-of w-down)) 1)
(check-equal? (docs-state-name (docs-sexpr->state (world-plugin-state w-down 'docs)))
              "main-extra")
;; Up 回到 main。
(define-values (w-up _fx-up) (step caps w-down (list 'key (key 'up))))
(check-equal? (completion-state-index (cstate-of w-up)) 0)

;; Enter 接受：只插入 completion-insert-text（suffix "in"），关闭菜单并 suppress 下一次变化。
(define-values (w-acc fx-acc) (step caps w-up (list 'key (key 'enter))))
(check-false (completion-state-open? (cstate-of w-acc)))
(check-equal? (list-ref (string-split (q-doc-text w-acc editor-doc-id) "\n" #:trim? #f) 2)
              "  (main add1 xs))")
(check-true (completion-state-suppress-next? (cstate-of w-acc)))

;; 接受后的下一次变化不再触发 timer，并清掉 suppress。
(define-values (w-acc2 _fx-p) (surface-set-point! caps w-acc editor-vid 3 0))
(define-values (w-next fx-next) (surface-insert! caps w-acc2 editor-vid "z"))
(check-true (no-timer? fx-next))
(check-false (completion-state-suppress-next? (cstate-of w-next)))

;;; ════════════════ 2. 只有 prefix 本身候选：不弹 popup，Enter 仍换行 ════════════════

(let ()
  (define t (string-append "#lang racket\n"
                           "(define (main xs)\n"
                           "  main\n"))
  (define-values (p w0)
    (bootstrap #:initial-text t #:initial-name "only.rkt"
               #:initial-path "/tmp/completion-only.rkt"
               #:plugins (list workspace-plugin
                               (make-completion-plugin))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _ign137) (surface-set-point! c w1 editor-vid 2 6))
  (define-values (w3 _fx3) (step c w2 (list 'key (key 'o 'ctrl))))
  (define cs (cstate-of w3))
  (check-true (and (member "main" (completion-state-candidates cs)) #t))
  ;; 手动 C-o 即使只有当前词本身这一个候选，也要打开菜单给出可见反馈。
  (check-true (completion-state-open? cs))
  (check-equal? (length (get-overlays c w3)) 1)
  (define before (q-doc-text w3 editor-doc-id))
  (define-values (w4 _fx4) (step c w3 (list 'key (key 'enter))))
  (check-false (completion-state-open? (cstate-of w4)))
  (check-equal? (q-doc-text w4 editor-doc-id) before))

;;; ════════════════ 3. changes -> 停顿延迟 timer -> 自动开本地菜单 + job ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text text #:initial-name "auto.rkt"
               #:initial-path "/tmp/completion-auto.rkt"
               #:plugins (list workspace-plugin
                               (make-docs-plugin #:pane-id 'docs)
                               (make-completion-plugin))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  ;; 编辑后在原位置不动：停顿后自动打开本地菜单 + 提交 job。
  (define-values (w2 _ign160) (surface-set-point! c w1 editor-vid 2 5))
  (define-values (w3 fx3) (surface-insert! c w2 editor-vid "i"))
  (define te (find-timer fx3))
  (check-true (and te #t))
  (check-equal? (list-ref te 3) 600)
  (define tid (list-ref te 2))
  (define-values (w4 fx4) (step c w3 (list 'timer tid)))
  (define cs4 (cstate-of w4))
  (check-equal? (completion-state-timer-id cs4) #f)
  (check-true (completion-state-open? cs4))
  (check-true (and (member "main" (completion-state-candidates cs4)) #t))
  (check-true (and (find-job fx4 'completion) #t))
  ;; 编辑后移动光标到单词末尾：不应触发自动补全。
  (define-values (w5 _ign161) (surface-set-point! c w1 editor-vid 3 0))
  (define-values (w6 fx6) (surface-insert! c w5 editor-vid "x"))
  (define te6 (find-timer fx6))
  (check-true (and te6 #t))
  (define-values (w7 _ign162) (surface-set-point! c w6 editor-vid 2 5))
  (define-values (w8 fx8) (step c w7 (list 'timer (list-ref te6 2))))
  (check-equal? (completion-state-timer-id (cstate-of w8)) #f)
  (check-false (completion-state-open? (cstate-of w8)))
  (check-false (and (find-job fx8 'completion) #t))
  ;; 光标前一个字符不是字母时不自动触发。
  (define-values (w9 _ign163) (surface-set-point! c w1 editor-vid 2 2))
  (define-values (w10 fx10) (surface-insert! c w9 editor-vid "9"))
  (define te10 (find-timer fx10))
  (check-true (and te10 #t))
  (define-values (w11 _fx11) (step c w10 (list 'timer (list-ref te10 2))))
  (check-false (completion-state-open? (cstate-of w11)))
  ;; 删除后光标前仍有字母：允许触发。
  (define-values (w12 _ign164) (surface-set-point! c w1 editor-vid 2 5))
  (define-values (w13 _ign165) (surface-insert! c w12 editor-vid "x"))
  (define-values (w14 fx14) (surface-delete! c w13 editor-vid 'backspace))
  (define te14 (find-timer fx14))
  (check-true (and te14 #t))
  (define-values (w15 _fx15) (step c w14 (list 'timer (list-ref te14 2))))
  (check-true (completion-state-open? (cstate-of w15))))

;;; ════════════════ 4. C：include 上下文空 prefix 可打开，候选为头文件 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#include <\n"
               #:initial-name "demo.c"
               #:initial-path "/tmp/completion-demo.c"
               #:plugins (list (make-completion-plugin))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _ign185) (surface-set-point! c w1 editor-vid 0 10))
  (define-values (w3 _fx3) (step c w2 (list 'key (key 'o 'ctrl))))
  (define cs (cstate-of w3))
  (check-true (completion-state-open? cs))
  (check-true (and (member "stdio.h" (completion-state-candidates cs)) #t)))

;;; ════════════════ 5. anchor 改变关闭旧菜单；大量候选几何不越界 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text text #:initial-name "geom.rkt"
               #:initial-path "/tmp/completion-geom.rkt"
               #:plugins (list workspace-plugin
                               (make-completion-plugin))
               #:screen (rect 0 0 50 12)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _ign202) (surface-set-point! c w1 editor-vid 2 5))
  (define-values (w3 fx3) (step c w2 (list 'key (key 'o 'ctrl))))
  (define comp-job (find-job fx3 'completion))
  (check-true (and comp-job #t))
  (define many
    (for/list ([i (in-range 40)]) (format "main-candidate-~a" i)))
  (define-values (w4 _fx4)
    (step c w3 (list 'job-result (list-ref comp-job 2) 'completion
                     many (list 'completion (q-doc-version w3 editor-doc-id)))))
  (define rect-data (completion-state-popup-rect (cstate-of w4)))
  (check-true (and (list? rect-data) (= (length rect-data) 4)))
  (define cr (q-content-rect w4))
  (define pr (apply rect rect-data))
  (check-true (>= (rect-x pr) (rect-x cr)))
  (check-true (<= (rect-right pr) (rect-right cr)))
  (check-true (>= (rect-y pr) (rect-y cr)))
  (check-true (<= (rect-bottom pr) (rect-bottom cr)))
  (check-true (<= (rect-h pr) (rect-h cr)))

  ;; 选中项越过弹窗底部时，可见窗口必须向下滚动并保持选中项可见。
  (define inner-h (- (rect-h pr) 2))
  (check-true (> inner-h 0))
  (check-true (< inner-h (length many)))
  (define w4-sync (resize-step c w4))
  (define first-lines (q-doc-lines w4-sync (q-display-doc-id-for w4-sync 'completion 'main)))
  (check-equal? (length first-lines) inner-h)
  (define w-run
    (for/fold ([w w4-sync]) ([k (in-range 1 (+ inner-h 3))])
      (define-values (w* _fx*)
        (step c w (list 'key (key 'down))))
      (define cs* (cstate-of w*))
      (define idx (completion-state-index cs*))
      (check-equal? idx k)
      (define lines (q-doc-lines w* (q-display-doc-id-for w* 'completion 'main)))
      (define cursor-row (q-view-point-line w* (q-display-view-id-for w* 'completion 'main)))
      (check-equal? (length lines) inner-h)
      (check-true (and (>= cursor-row 0) (< cursor-row inner-h)))
      (check-equal? (string-trim (list-ref lines cursor-row))
                    (list-ref many idx))
      (check-equal? (q-view-face-at w* (q-display-view-id-for w* 'completion 'main) cursor-row 0)
                    'completion-selected)
      w*))
  ;; 再从底部回退一步，窗口保持选中项可见。
  (define-values (w-up1 _fx-up1)
    (step c w-run (list 'key (key 'up))))
  (define cs-up (cstate-of w-up1))
  (define lines-up (q-doc-lines w-up1 (q-display-doc-id-for w-up1 'completion 'main)))
  (define cursor-up (q-view-point-line w-up1 (q-display-view-id-for w-up1 'completion 'main)))
  (check-equal? (string-trim (list-ref lines-up cursor-up))
                (list-ref many (completion-state-index cs-up)))

  ;; 光标 move 后 anchor 变化 -> 下一次 sync 关闭菜单。
  (define-values (w5 _ign222) (surface-set-point! c w-up1 editor-vid 2 6))
  (define w6 (resize-step c w5))
  (check-false (completion-state-open? (cstate-of w6)))
  (check-equal? (get-overlays c w6) '()))

;;; ════════════════ 6. C：候选人本身排第一；docs 跟随输入 / 选中的候选 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "int"
               #:initial-name "demo.c"
               #:initial-path "/tmp/completion-demo.c"
               #:plugins (list (make-docs-plugin #:pane-id 'docs)
                               (make-completion-plugin))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx-pt) (surface-set-point! c w1 editor-vid 0 3))
  (define-values (w3 fx3) (step c w2 (list 'key (key 'o 'ctrl))))
  (define cs (cstate-of w3))
  ;; 前缀本身 "int" 排第一并默认选中，docs 查询的也是当前前缀。
  (check-equal? (car (completion-state-candidates cs)) "int")
  (check-true (and (member "int8_t" (completion-state-candidates cs)) #t))
  (check-equal? (docs-state-name (docs-sexpr->state (world-plugin-state w3 'docs)))
                "int")
  (define comp-job (find-job fx3 'completion))
  (define docs-job (find-job fx3 'docs))
  (check-true (and comp-job #t))
  (check-true (and docs-job #t))
  (check-equal? (list-ref docs-job 5) (list 'docs "int"))

  ;; 输入继续变化：弹窗立即收起并重新排停顿 timer；旧的 completion job 结果不能把 docs 拉回旧词。
  (define-values (w4 fx4) (surface-insert! c w3 editor-vid "8"))
  (check-false (completion-state-open? (cstate-of w4)))
  (define te4 (find-timer fx4))
  (check-true (and te4 #t))
  (check-equal? (list-ref te4 3) 600)
  (define-values (w5 fx5)
    (step c w4
          (list 'job-result (list-ref comp-job 2) 'completion
                (list "int" "int8_t" "int16_t")
                (list 'completion (q-doc-version w4 editor-doc-id)))))
  (check-equal? (docs-state-name (docs-sexpr->state (world-plugin-state w5 'docs)))
                "int")
  (check-false (find-job fx5 'docs)))

;; 只有“输入本身”这一个候选时，手动 C-o 仍打开菜单，docs 跟随当前输入。
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "return"
               #:initial-name "demo2.c"
               #:initial-path "/tmp/completion-demo2.c"
               #:plugins (list (make-docs-plugin #:pane-id 'docs)
                               (make-completion-plugin))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx-pt2) (surface-set-point! c w1 editor-vid 0 6))
  (define-values (w3 fx3) (step c w2 (list 'key (key 'o 'ctrl))))
  (check-true (completion-state-open? (cstate-of w3)))
  (check-equal? (docs-state-name (docs-sexpr->state (world-plugin-state w3 'docs)))
                "return")
  (define docs-job (find-job fx3 'docs))
  (check-true (and docs-job #t))
  (check-equal? (list-ref docs-job 5) (list 'docs "return")))

;;; ════════════════ 7. 补全联动文档：解锁后查询结果必须跟随候选，缺失文档不回退旧候选 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define (main xs)\n  (ma add1 xs))\n"
               #:initial-name "follow.rkt"
               #:initial-path "/tmp/completion-follow.rkt"
               #:plugins (list workspace-plugin
                               (make-docs-plugin #:pane-id 'docs)
                               (make-completion-plugin))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _u1) (surface-set-point! c w1 editor-vid 2 5))

  ;; 先让 docs 显示并锁定旧词 legacy。
  (define-values (w-seed fx-seed)
    (resolve-action-effects c w2 (list (list 'action 'docs/show "legacy"))))
  (define seed-job (find-job fx-seed 'docs))
  (check-true (and seed-job #t))
  (define-values (w-seeded _u2)
    (step c w-seed (list 'job-result (list-ref seed-job 2) 'docs
                         (list "legacy" "── 文档 ──" "body legacy")
                         (list 'docs "legacy"))))
  (define-values (w10 _u3) (step c w-seeded (list 'key (key 'd 'ctrl))))
  (define-values (w-locked _u4) (step c w10 (list 'key (key 'l))))
  (check-true (docs-entry-locked?
               (docs-current-entry (docs-sexpr->state (world-plugin-state w-locked 'docs)))))

  ;; 锁定期间补全首屏查候选（结果被压入历史但不显示）。
  (define-values (w-opened fx-opened) (step c w-locked (list 'key (key 'o 'ctrl))))
  (define cs-opened (cstate-of w-opened))
  (define selected (car (completion-state-candidates cs-opened)))
  (define follow-job (find-job fx-opened 'docs))
  (check-true (and follow-job #t))
  (check-equal? (list-ref follow-job 5) (list 'docs selected))

  ;; 结果到达前解锁：到达后必须显示新候选文档，而不是继续停在旧文档。
  (define-values (w-cd _u5) (step c w-opened (list 'key (key 'd 'ctrl))))
  (define-values (w-unlocked _u6) (step c w-cd (list 'key (key 'l))))
  (define-values (w-done _u7)
    (step c w-unlocked
          (list 'job-result (list-ref follow-job 2) 'docs
                (list selected "── 文档 ──" (format "body ~a" selected))
                (list 'docs selected))))
  (check-equal? (docs-state-name (docs-sexpr->state (world-plugin-state w-done 'docs)))
                selected)

  ;; 补全联动查询缺失文档：显示当前候选的缺失结果，不回退到旧候选文档。
  (define-values (w-opened2 fx-opened2) (step c w-done (list 'key (key 'o 'ctrl))))
  (define cs2 (cstate-of w-opened2))
  (define selected2 (car (completion-state-candidates cs2)))
  (define follow-job2 (find-job fx-opened2 'docs))
  (check-true (and follow-job2 #t))
  (define-values (w-missing _u8)
    (step c w-opened2
          (list 'job-result (list-ref follow-job2 2) 'docs
                (list selected2 "── 文档 ──" "没有找到这个标识符的库文档。")
                (list 'docs selected2))))
  (define st-missing (docs-sexpr->state (world-plugin-state w-missing 'docs)))
  (check-equal? (docs-state-name st-missing) selected2)
  (check-true (and (member "没有找到这个标识符的库文档。" (docs-state-lines st-missing)) #t)))

;;; ════════════════ 8. 滚动编辑区：popup 锚点离开视口时隐藏，回到视口恢复，不产生渲染错误 ════════════════

(let ()
  (define lines
    (append (list "#lang racket")
            (for/list ([i (in-range 210)])
              (format "(define (f~a xs) (+ xs ~a))" i i))))
  (define long-text (string-join lines "\n"))
  (define-values (p w0)
    (bootstrap #:initial-text long-text
               #:initial-name "scroll.rkt"
               #:initial-path "/tmp/completion-scroll.rkt"
               #:plugins (list workspace-plugin
                               (make-docs-plugin #:pane-id 'docs)
                               (make-completion-plugin))
               #:screen (rect 0 0 100 30)))
  (define c (make-caps p))
  (define-values (w1 _u0) (step c w0 (list 'resize 100 30)))
  (define-values (w2 _u1) (surface-set-point! c w1 editor-vid 5 5))
  (define-values (w3 _u2) (step c w2 (list 'key (key 'o 'ctrl))))
  (define (overlays-of w)
    (define-values (_w ovs) (run-plugin-overlays c w))
    ovs)
  (define rs (box empty-render-state))
  (define (draw! w)
    (define ovs (overlays-of w))
    (define-values (rs* _r _s _scr _cold)
      (world->render-frame w (unbox rs) ovs))
    (set-box! rs rs*)
    ovs)
  (check-equal? (length (draw! w3)) 1)
  ;; 多次向下滚动，直到补全锚点行移出视口。
  (define w-out
    (for/fold ([w w3]) ([i (in-range 3)])
      (define-values (w* _fx) (step c w (list 'mouse 'scroll-down 10 40)))
      (check-equal? (length (draw! w*)) (if (>= i 1) 0 1))
      w*))
  (check-true (completion-state-open? (world-plugin-state w-out 'completion)))
  (check-false (completion-state-popup-rect (world-plugin-state w-out 'completion)))
  (check-equal? (q-errors w-out) '())
  ;; 滚回视口：popup 恢复。
  (define w-back
    (for/fold ([w w-out]) ([i (in-range 3)])
      (define-values (w* _fx) (step c w (list 'mouse 'scroll-up 10 40)))
      (draw! w*)
      w*))
  (check-true (completion-state-open? (world-plugin-state w-back 'completion)))
  (check-true (and (completion-state-popup-rect (world-plugin-state w-back 'completion)) #t))
  (check-equal? (length (overlays-of w-back)) 1)
  (check-equal? (q-errors w-back) '()))

(displayln "edit-tui-test/completion-parity.rkt: ok")
