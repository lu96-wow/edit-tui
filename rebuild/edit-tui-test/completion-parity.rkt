#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/model/world.rkt"
         "../edit-tui/model/query.rkt"
         "../edit-tui/model/program.rkt"
         "../edit-tui/model/overlay.rkt"
         "../edit-tui/ops/step.rkt"
         "../edit-tui/ops/surface.rkt"
         "../edit-tui/ops/runtime.rkt"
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
                             (make-docs-plugin #:view docs-vid #:pane-id 'docs)
                             (make-completion-plugin #:view completion-vid))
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
(check-true (string-contains? (q-view-text w-res docs-vid) "main"))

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
(check-true (and (list-ref (cstate-of w-acc) 13) #t))

;; 接受后的下一次变化不再触发 timer，并清掉 suppress。
(define-values (w-acc2 _fx-p) (surface-set-point! caps w-acc editor-vid 3 0))
(define-values (w-next fx-next) (surface-insert! caps w-acc2 editor-vid "z"))
(check-true (no-timer? fx-next))
(check-false (and (list-ref (cstate-of w-next) 13) #t))

;;; ════════════════ 2. 只有 prefix 本身候选：不弹 popup，Enter 仍换行 ════════════════

(let ()
  (define t (string-append "#lang racket\n"
                           "(define (main xs)\n"
                           "  main\n"))
  (define-values (p w0)
    (bootstrap #:initial-text t #:initial-name "only.rkt"
               #:initial-path "/tmp/completion-only.rkt"
               #:plugins (list workspace-plugin
                               (make-completion-plugin #:view completion-vid))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _ign137) (surface-set-point! c w1 editor-vid 2 6))
  (define-values (w3 _fx3) (step c w2 (list 'key (key 'o 'ctrl))))
  (define cs (cstate-of w3))
  (check-true (and (member "main" (completion-state-candidates cs)) #t))
  (check-false (completion-state-open? cs))
  (check-equal? (get-overlays c w3) '())
  (define before (q-doc-text w3 editor-doc-id))
  (define-values (w4 _fx4) (step c w3 (list 'key (key 'enter))))
  (check-not-equal? (q-doc-text w4 editor-doc-id) before))

;;; ════════════════ 3. changes -> 180ms timer -> 自动开本地菜单 + job ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text text #:initial-name "auto.rkt"
               #:initial-path "/tmp/completion-auto.rkt"
               #:plugins (list workspace-plugin
                               (make-docs-plugin #:view docs-vid #:pane-id 'docs)
                               (make-completion-plugin #:view completion-vid))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  ;; 在末尾空行编辑，随后把光标放回 prefix "ma"。
  (define-values (w2 _ign160) (surface-set-point! c w1 editor-vid 3 0))
  (define-values (w3 fx3) (surface-insert! c w2 editor-vid "x"))
  (define te (find-timer fx3))
  (check-true (and te #t))
  (check-equal? (list-ref te 3) 180)
  (define tid (list-ref te 2))
  (define-values (w4 _ign166) (surface-set-point! c w3 editor-vid 2 5))
  (define-values (w5 fx5) (step c w4 (list 'timer tid)))
  (define cs5 (cstate-of w5))
  (check-equal? (list-ref cs5 10) #f)
  (check-true (completion-state-open? cs5))
  (check-true (and (member "main" (completion-state-candidates cs5)) #t))
  (check-true (and (find-job fx5 'completion) #t)))

;;; ════════════════ 4. C：include 上下文空 prefix 可打开，候选为头文件 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#include <\n"
               #:initial-name "demo.c"
               #:initial-path "/tmp/completion-demo.c"
               #:plugins (list (make-completion-plugin #:view completion-vid))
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
                               (make-completion-plugin #:view completion-vid))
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
  (define rect-data (list-ref (cstate-of w4) 14))
  (check-true (and (list? rect-data) (= (length rect-data) 4)))
  (define cr (q-content-rect w4))
  (define pr (apply rect rect-data))
  (check-true (>= (rect-x pr) (rect-x cr)))
  (check-true (<= (rect-right pr) (rect-right cr)))
  (check-true (>= (rect-y pr) (rect-y cr)))
  (check-true (<= (rect-bottom pr) (rect-bottom cr)))
  (check-true (<= (rect-h pr) (rect-h cr)))

  ;; 光标 move 后 anchor 变化 -> 下一次 sync 关闭菜单。
  (define-values (w5 _ign222) (surface-set-point! c w4 editor-vid 2 6))
  (define w6 (resize-step c w5))
  (check-false (completion-state-open? (cstate-of w6)))
  (check-equal? (get-overlays c w6) '()))

(displayln "rebuild/edit-tui-test/completion-parity.rkt: ok")
