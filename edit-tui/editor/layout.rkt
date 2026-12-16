#lang racket

;;; edit-tui/editor/layout.rkt —— 布局操作面
;;;
;;; 布局本身是纯值（core/layout），这里只负责：
;;;   · 把 layout 放进 core state
;;;   · split 只创建空 pane，不创建 / 复用 view
;;;   · focus / close / resize 只改布局与焦点
;;;   · 跑 layout 扩展点
;;;
;;; 插件通过 editor/api/* 拿到 editor-split! / editor-close! / editor-focus! /
;;; editor-resize!；
;;; layout-context 只在 editor/host 内部使用。鼠标与 sidebar chrome 分别在
;;; features/mouse 与 features/sidebar。

(require "../core/layout/api.rkt"
         "../core/projection/api.rkt"
         "../core/focus/api.rkt"
         (prefix-in p: "../core/pane/api.rkt")
         "engine/read.rkt"
         "context.rkt"
         "state.rkt"
         "area.rkt"
         "hooks.rkt")

(provide (struct-out layout-context)
         make-layout-context
         editor-render-panels
         editor-focus-pane-id
         editor-focus-pane
         editor-focus-pane-kind
         editor-focus-view-id
         editor-focus-view
         editor-focus-view-if-attached!
         editor-focus-content-rect
         editor-visible-editor-panes
         editor-split!
         editor-close!
         editor-focus!
         editor-resize!
         editor-cycle-editor-view!
         editor-toggle-pane!
         editor-pane-visible?)

;;; ════════════════ 配置 ════════════════


;;; ════════════════ 初始布局 ════════════════


;;; ════════════════ 查询 ════════════════

(define (editor-focus-pane-id state)
  (define l (state-layout state))
  (and l (layout-focus l)))

(define (editor-focus-pane state)
  (define l (state-layout state))
  (and l (layout-pane l (layout-focus l))))

(define (editor-focus-pane-kind state)
  (define p (editor-focus-pane state))
  (and p (p:pane-kind p)))

(define (editor-focus-view-id state)
  (define p (editor-focus-pane state))
  (and p (p:pane-active p)))

;; focus 一个已经挂在 pane 上的 view；detached -> attached? = #f，由调用方 placement。
;; view 在别的编辑区时先切过去，再聚焦；这样 resources / bilingual / open
;; 不会把“已挂载但在别处”的 view 误判成 detached。
(define (editor-focus-view-if-attached! ed state vid)
  (define loc (editor-view-location state vid))
  (cond
    [(not loc) (values state '() #f)]
    [else
     (define area-id (view-location-area-id loc))
     (define state-switched (editor-switch-area state area-id))
     (define l (state-layout state-switched))
     (define pid (and l vid (layout-pane-for-view l vid)))
     (cond
       [(not pid) (values state-switched '() #f)]
       [else
        (define-values (l* ok?) (layout-pane-set-active-view l pid vid))
        (define l** (if ok? (layout-set-focus l* pid) (layout-set-focus l pid)))
        (values (state-with-layout state-switched l**) '() #t)])]))

(define (editor-focus-view ed state)
  (define vid (editor-focus-view-id state))
  (and vid (engine-view-object (editor-engine ed) vid)))

;; focus pane 的内容区 rect（给 completion popup 定位）。
(define (editor-focus-content-rect state)
  (define l (state-layout state))
  (define area (state-screen state))
  (define pid (editor-focus-pane-id state))
  (and l area pid (layout-content-rect l area pid)))

;; 可见 editor pane（按树序）。
(define (editor-visible-editor-panes state)
  (define l (state-layout state))
  (and l
       (for/list ([pid (in-list (layout-visible-pane-ids l))]
                  #:when (eq? (p:pane-kind (layout-pane l pid)) 'editor))
         pid)))

;; layout -> repo core panes（给 host 渲染 / 命中用）。
(define (editor-render-panels ed state)
  (define l (state-layout state))
  (define area (state-screen state))
  (and l area
       (layout->render-panels l area
                              #:view-object
                              (λ (vid) (engine-view-object (editor-engine ed) vid))
                              #:focus-pane (layout-focus l))))

;;; ════════════════ layout 扩展点 ════════════════

;; action : 'split | 'close | 'focus
(struct layout-context
  (engine
   state
   action
   from-pane
   to-pane
   dir
   result)   ; before #f；after = 新 layout | #f
  #:transparent)

(define (make-layout-context engine state action
                             #:from-pane [from #f]
                             #:to-pane [to #f]
                             #:dir [dir #f]
                             #:result [result #f])
  (layout-context engine state action from to dir result))

(define (run-before registry operation ctx state)
  (run-before-hooks registry operation ctx state))

(define (run-after registry operation ctx state)
  (run-after-hooks registry operation ctx state))

(define (flash state text)
  (values (state-with-flash state text) '()))

;;; ════════════════ split ════════════════

(define (editor-split! ed state dir)
  (define engine (editor-engine ed))
  (define l (state-layout state))
  (define from (and l (layout-focus l)))
  (define p (and from (layout-pane l from)))
  (cond
    [(not l) (flash state "split: no layout")]
    [(not p) (flash state "split: no focused pane")]
    [(not (eq? (p:pane-kind p) 'editor)) (flash state "split: focus is not editor")]
    [else
     (define ctx0 (make-layout-context engine state 'split #:from-pane from #:dir dir))
     (define-values (ctx1 state1 actions1 allow?)
       (run-before (editor-registry ed) 'layout-split ctx0 state))
     (cond
       [(not allow?) (values state1 actions1)]
       [else
        (define l1 (state-layout state1))
        (define new-pid (state-next-pane-id state1))
        (define-values (l2 ok?)
          (layout-split l1 from dir new-pid #:config (state-layout-config state)))
        (cond
          [(not ok?) (flash state1 "split failed")]
          [else
           ;; 新 pane 是空面板：views / active 都是 #f，不创建也不复用 view。
           (define l3 (layout-set-focus l2 new-pid))
           (define state2
             (state-with-next-pane-id
              (state-with-layout state1 l3)
              (add1 new-pid)))
           (define ctx2
             (struct-copy layout-context ctx1
                          [state state2]
                          [to-pane new-pid]
                          [result l3]))
           (define-values (_ctx3 state3 actions3)
             (run-after (editor-registry ed) 'layout-split ctx2 state2))
           (values state3 (append actions1 actions3))])])]))

;;; ════════════════ close ════════════════

(define (editor-close! ed state)
  (define engine (editor-engine ed))
  (define l (state-layout state))
  (define from (and l (layout-focus l)))
  (define p (and from (layout-pane l from)))
  (define editors (editor-visible-editor-panes state))
  (cond
    [(not l) (flash state "close: no layout")]
    [(not p) (flash state "close: no focused pane")]
    [(not (eq? (p:pane-kind p) 'editor)) (flash state "close: focus is not editor")]
    [else
     (define last-editor? (<= (length editors) 1))
     (define ctx0 (make-layout-context engine state 'close #:from-pane from))
     (define-values (ctx1 state1 actions1 allow?)
       (run-before (editor-registry ed) 'layout-close ctx0 state))
     (cond
       [(not allow?) (values state1 actions1)]
       [else
        (define l1 (state-layout state1))
        ;; 还有别的 editor：删掉当前 pane。
        ;; 最后一个 editor：只清空 views，保留 pane slot；view/resource 仍可再 placement。
        (define-values (l2 ok?)
          (if last-editor?
              (layout-pane-clear-content l1 from)
              (layout-pane-remove l1 from #:config (state-layout-config state))))
        (cond
          [(not ok?) (flash state1 "close failed")]
          [else
           ;; 关闭 pane 只从布局摘掉；view / resource 仍然存在，可再 placement。
           (define state2 (state-with-layout state1 l2))
           (define ctx2
             (struct-copy layout-context ctx1 [state state2] [result l2]))
           (define-values (_ctx3 state3 actions3)
             (run-after (editor-registry ed) 'layout-close ctx2 state2))
           (values state3 (append actions1 actions3))])])]))

;;; ════════════════ resize ════════════════

;; 调焦点 pane 自己的尺寸：left/right 改宽，up/down 改高。
;; 真正的 split 定位与 seam 换算在 core/layout/ops.rkt。
(define (editor-resize! ed state dir)
  (define l (state-layout state))
  (define area (state-screen state))
  (define pid (and l (layout-focus l)))
  (cond
    [(or (not l) (not area) (not pid))
     (flash state "resize: no focused pane")]
    [else
     (define-values (l* ok?)
       (layout-pane-resize l area pid dir
                            #:config (state-layout-config state)))
     (if ok?
         (values (state-with-layout state l*) '())
         (flash state "resize: no adjustable split"))]))

;;; ════════════════ focus ════════════════

;; 侧栏 tab：filetree <-> resources。
;; 通用 pane 显隐（docs 等）。
(define (editor-pane-visible? state pid)
  (define l (state-layout state))
  (and l pid (layout-pane-visible? l pid)))

(define (editor-toggle-pane! ed state pid)
  (define l (state-layout state))
  (define area (state-screen state))
  (cond
    [(or (not l) (not area) (not pid)) (flash state "pane: no target")]
    [else
     (define visible? (layout-pane-visible? l pid))
     (define-values (l* ok?)
       (if visible?
           (layout-pane-hide l area pid #:config (state-layout-config state))
           (layout-pane-show l area pid #:config (state-layout-config state))))
     (if ok?
         (values (state-with-layout state l*) '())
         (flash state "pane toggle failed"))]))

(define (editor-cycle-editor-view! ed state [step 1])
  (define p (editor-focus-pane state))
  (cond
    [(or (not p) (not (eq? (p:pane-kind p) 'editor)))
     (flash state "tab: focus is not editor")]
    [else
     (define l (state-layout state))
     (define-values (l* ok?)
       (layout-pane-cycle-active-view l (p:pane-id p) step))
     (if ok?
         (values (state-with-layout state l*) '())
         (flash state "tab: pane has no views"))]))


(define (editor-focus! ed state dir)
  (define l (state-layout state))
  (define area (state-screen state))
  (define from (and l (layout-focus l)))
  (cond
    [(or (not l) (not area)) (flash state "focus: no layout / area")]
    [else
     (define to (layout-focus-neighbor l area (state-layout-config state) from dir))
     (cond
       [(not to) (flash state "no focus neighbor")]
       [else
        (define ctx0
          (make-layout-context (editor-engine ed) state 'focus
                               #:from-pane from #:to-pane to #:dir dir))
        (define-values (ctx1 state1 actions1 allow?)
          (run-before (editor-registry ed) 'layout-focus ctx0 state))
        (cond
          [(not allow?) (values state1 actions1)]
          [else
           (define l1 (state-layout state1))
           (define l2 (layout-set-focus l1 to))
           (define state2 (state-with-layout state1 l2))
           (define ctx2
             (struct-copy layout-context ctx1 [state state2] [result l2]))
           (define-values (_ctx3 state3 actions3)
             (run-after (editor-registry ed) 'layout-focus ctx2 state2))
           (values state3 (append actions1 actions3))])])]))
