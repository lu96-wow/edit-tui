#lang racket

;;; edit-tui/core/layout/ops.rkt —— split tree 的结构编辑 / 焦点回退 / 拖动
;;;
;;; 建 split、attach / remove / hide / show、改比例、拖 seam、校验。
;;; rect 换算走 solve.rkt；树结构走 tree.rkt。
;;; 修改布局不碰 view / engine —— 那些由调用方（app / runtime）处理。
;;;
;;; config 是**必填参数**：这一层不知道任何具体 kind 规则。
;;; 具体配置由宿主选择（config/layout/default.rkt）并传进来。

(require racket/list
         (only-in "../../../rebuild/core/api/value.rkt" rect rect? rect-x rect-y rect-w rect-h rect-right rect-bottom rect-inset rect-inset-sides rect-contains?)
         "config.rkt"
         "../pane/model.rkt"
         "tree.rkt"
         "solve.rkt")

(provide
 (struct-out drag)
 find-parent-split
 replace-leaf
 update-split
 find-split
 remove-leaf
 direction->axis
 tree-has-leaf?
 pane-focusable?
 first-focusable-in-node
 first-focusable-pane-id
 sibling-path
 layout-focus-fallback
 insert-node
 layout-split
 layout-pane-attach
 layout-pane-remove
 layout-pane-clear-content
 layout-pane-set-fixed
 layout-pane-resize
 visible-children
 pane-min-size
 pane-max-size
 node-min-size
 node-max-size
 seam-bounds
 layout-split-set-ratio
 layout-seam-resize
 layout-seam-drag-start
 layout-seam-drag-move
 parent-rect-for
 axis-size
 layout-pane-hide
 restore-ratio
 layout-pane-show
 layout-validate
 layout-valid?)

;;; ════════════════ 树更新 ════════════════

(define (find-parent-split n id)
  ;; → (values parent-split side) | (values #f #f)
  ;; side = 'left | 'right
  (cond
    [(not n) (values #f #f)]
    [(leaf? n) (values #f #f)]
    [else
     (define ls (split-left n))
     (define rs (split-right n))
     (cond
       [(and (leaf? ls) (equal? (leaf-pane-id ls) id))
        (values n 'left)]
       [(and (leaf? rs) (equal? (leaf-pane-id rs) id))
        (values n 'right)]
       [else
        (define-values (p side) (find-parent-split ls id))
        (if p
            (values p side)
            (find-parent-split rs id))])]))

(define (replace-leaf n id replacement)
  (cond
    [(not n) #f]
    [(leaf? n) (if (equal? (leaf-pane-id n) id) replacement n)]
    [else (split (split-id n) (split-axis n)
                 (replace-leaf (split-left n) id replacement)
                 (replace-leaf (split-right n) id replacement)
                 (split-ratio n))]))

(define (update-split n sid f)
  ;; → (values node' changed?)
  (cond
    [(not n) (values #f #f)]
    [(leaf? n) (values n #f)]
    [(equal? (split-id n) sid) (values (f n) #t)]
    [else
     (define-values (l l?) (update-split (split-left n) sid f))
     (define-values (r r?) (update-split (split-right n) sid f))
     (values (split (split-id n) (split-axis n) l r (split-ratio n))
             (or l? r?))]))

(define (find-split n sid)
  (cond
    [(not n) #f]
    [(leaf? n) #f]
    [(equal? (split-id n) sid) n]
    [else (or (find-split (split-left n) sid)
              (find-split (split-right n) sid))]))

;; → (values node'|#f direct-removed? found?)
(define (remove-leaf n id)
  (cond
    [(not n) (values #f #f #f)]
    [(leaf? n)
     (if (equal? (leaf-pane-id n) id)
         (values #f #t #t)
         (values n #f #f))]
    [else
     (define-values (l l-direct? l-found?) (remove-leaf (split-left n) id))
     (define-values (r r-direct? r-found?) (remove-leaf (split-right n) id))
     (cond
       [(and l-direct? r-direct?) (values #f #t #t)]
       [l-direct? (values r #f #t)]
       [r-direct? (values l #f #t)]
       [else (values (split (split-id n) (split-axis n) l r (split-ratio n))
                     #f (or l-found? r-found?))])]))


;;; ════════════════ 方向 / 插入 ════════════════

(define (direction->axis dir)
  (case dir
    [(left)  (values 'lr #t)]
    [(right) (values 'lr #f)]
    [(up)    (values 'tb #t)]
    [(down)  (values 'tb #f)]
    [else (error 'layout "dir 要是 left/right/up/down：~a" dir)]))

(define (tree-has-leaf? n id)
  (cond
    [(not n) #f]
    [(leaf? n) (equal? (leaf-pane-id n) id)]
    [else (or (tree-has-leaf? (split-left n) id)
              (tree-has-leaf? (split-right n) id))]))

;;; ════════════════ 焦点回退 ════════════════

(define (pane-focusable? l config id)
  (define p (layout-pane l id))
  (and p
       (pane-visible? p)
       (config-pane-focusable? config (pane-kind p))))

(define (first-focusable-in-node l config n)
  (cond
    [(not n) #f]
    [(leaf? n)
     (define id (leaf-pane-id n))
     (and (pane-focusable? l config id) id)]
    [else (or (first-focusable-in-node l config (split-left n))
              (first-focusable-in-node l config (split-right n)))]))

(define (first-focusable-pane-id l config)
  (first-focusable-in-node l config (layout-root l)))

;; 从内到外的兄弟节点：先父 split 的兄弟，再更上层。
(define (sibling-path n id)
  (cond
    [(not n) '()]
    [(leaf? n) '()]
    [else
     (define l (split-left n))
     (define r (split-right n))
     (cond
       [(tree-has-leaf? l id) (cons r (sibling-path l id))]
       [(tree-has-leaf? r id) (cons l (sibling-path r id))]
       [else '()])]))

;; 失去焦点的 pane：兄弟子树优先，然后逐层向上，最后第一个可聚焦 pane。
(define (layout-focus-fallback l config id)
  (or (for/or ([n (in-list (sibling-path (layout-root l) id))])
        (first-focusable-in-node l config n))
      (first-focusable-pane-id l config)))


;; → (values layout' split-id|#f ok?)
(define (insert-node l target-id dir new-pane #:ratio [ratio 1/2])
  (define target-pane (layout-pane l target-id))
  (cond
    [(not target-pane) (values l #f #f)]
    [(not (tree-has-leaf? (layout-root l) target-id)) (values l #f #f)]
    [(not (pane-visible? target-pane)) (values l #f #f)]
    [(layout-pane l (pane-id new-pane))
     (error 'layout-pane-attach "pane id 已存在：~a" (pane-id new-pane))]
    [else
     (define-values (axis new-first?) (direction->axis dir))
     (define sid (layout-next-split-id l))
     (define old-leaf (leaf target-id))
     (define new-leaf (leaf (pane-id new-pane)))
     (define node (if new-first?
                      (split sid axis new-leaf old-leaf ratio)
                      (split sid axis old-leaf new-leaf ratio)))
     (define l1 (struct-copy layout l
                             [root (replace-leaf (layout-root l) target-id node)]
                             [pane-map (hash-set (layout-pane-map l)
                                                  (pane-id new-pane) new-pane)]
                             [next-split-id (add1 sid)]))
     (values l1 sid #t)]))

(define (layout-split l target-id dir new-pane-id
                      #:ratio [ratio 1/2]
                      #:config config)
  (define target (layout-pane l target-id))
  (cond
    [(not target) (values l #f)]
    [(not (config-pane-splittable? config (pane-kind target))) (values l #f)]
    [(pane-hidden? target) (values l #f)]
    [else
     ;; 新 pane 与目标同 kind、空内容；固定尺寸不继承。
     (define p (make-pane new-pane-id (pane-kind target)
                           #:views '()
                           #:active #f
                           #:borders (pane-borders target)
                           #:face (pane-face target)
                           #:weight (pane-weight target)))
     (define-values (l* _sid ok?) (insert-node l target-id dir p #:ratio ratio))
     (values l* ok?)]))

(define (layout-pane-attach l target-id dir p #:ratio [ratio 1/2])
  (define-values (l* _sid ok?) (insert-node l target-id dir p #:ratio ratio))
  (values l* ok?))

;;; ════════════════ 删除 / 清空 ════════════════

(define (layout-pane-remove l id #:config config)
  (define p (layout-pane l id))
  (cond
    [(not p) (values l #f)]
    [(not (config-pane-deletable? config (pane-kind p))) (values l #f)]
    [else
     ;; fallback 必须在删除前从旧树算：删除后 id 已不在树里，
     ;; sibling-path 找不到它的兄弟，焦点会错误地落到第一个 pane。
     (define fallback
       (and (equal? (layout-focus l) id)
            (layout-focus-fallback l config id)))
     (define-values (root* _direct? found?) (remove-leaf (layout-root l) id))
     (cond
       [(not found?) (values l #f)]
       [else
        (define l1 (struct-copy layout l
                                [root root*]
                                [pane-map (hash-remove (layout-pane-map l) id)]))
        (define l2
          (if fallback
              (layout-set-focus l1 fallback)
              l1))
        (values l2 #t)])]))

;; 只清内容，不删 pane / split 关系。用于“最后一个 editor 关掉”。
(define (layout-pane-clear-content l id)
  (layout-pane-update l id
                       (λ (p) (pane-set-views p '() #f))))

(define (layout-pane-set-fixed l id axis value)
  (define pane-axis (case axis
                       [(lr) 'w]
                       [(tb) 'h]
                       [else (error 'layout-pane-set-fixed
                                    "axis 要是 'lr 或 'tb：~a" axis)]))
  (layout-pane-update l id (λ (p) (pane-set-fixed p pane-axis value))))

;;; ════════════════ 尺寸限制 ════════════════

(define (visible-children l n)
  (filter (λ (c) (layout-subtree-visible? l c))
          (list (split-left n) (split-right n))))

(define (pane-min-size l config id axis)
  (define p (layout-pane l id))
  (cond
    [(or (not p) (not (pane-visible? p))) 0]
    [else (pane-rule-min-size (config-pane-rule config (pane-kind p)) axis)]))

(define (pane-max-size l config id axis)
  (define p (layout-pane l id))
  (cond
    [(or (not p) (not (pane-visible? p))) #f]
    [else (pane-rule-max-size (config-pane-rule config (pane-kind p)) axis)]))

;; 子树沿某个轴的最小 / 最大格数。
;; 同轴 split：孩子加起来；垂直轴 split：取孩子的 max / min。
(define (node-min-size l config n axis)
  (cond
    [(not n) 0]
    [(leaf? n) (pane-min-size l config (leaf-pane-id n) axis)]
    [else
     (define kids (visible-children l n))
     (cond
       [(null? kids) 0]
       [(eq? (split-axis n) axis)
        (apply + (for/list ([c (in-list kids)]) (node-min-size l config c axis)))]
       [else
        (apply max (for/list ([c (in-list kids)]) (node-min-size l config c axis)))])]))

(define (node-max-size l config n axis)
  (cond
    [(not n) #f]
    [(leaf? n) (pane-max-size l config (leaf-pane-id n) axis)]
    [else
     (define kids (visible-children l n))
     (cond
       [(null? kids) #f]
       [(eq? (split-axis n) axis)
        (define ms (for/list ([c (in-list kids)]) (node-max-size l config c axis)))
        (and (for/and ([m (in-list ms)]) m) (apply + ms))]
       [else
        (define ms (filter values
                           (for/list ([c (in-list kids)])
                             (node-max-size l config c axis))))
        (and (pair? ms) (apply min ms))])]))

;; 接缝可移动范围 → (cons lower upper) | #f
(define (seam-bounds l config s E)
  (define axis (split-axis s))
  (define left (split-left s))
  (define right (split-right s))
  (define min-l (node-min-size l config left axis))
  (define max-l (node-max-size l config left axis))
  (define min-r (node-min-size l config right axis))
  (define max-r (node-max-size l config right axis))
  (define lower (max min-l (if max-r (max 0 (- E max-r)) 0)))
  (define upper (min (if max-l (min E max-l) E) (- E min-r)))
  (and (<= lower upper) (cons lower upper)))

;; 接缝哪一侧是 fixed。leaf 才有 fixed size；两边都 fixed 时优先左边。
(define (seam-fixed-side l s axis)
  (cond
    [(node-fixed-size l (split-left s) axis) 'left]
    [(node-fixed-size l (split-right s) axis) 'right]
    [else #f]))

;; 接缝左侧当前宽度（fixed 侧或 flex ratio）。
(define (seam-start-left l s E fixed-side)
  (define axis (split-axis s))
  (case fixed-side
    [(left) (node-fixed-size l (split-left s) axis)]
    [(right) (- E (node-fixed-size l (split-right s) axis))]
    [else (round-ratio E (split-ratio s))]))

;; 把“左侧宽度”写回 layout：fixed 侧改 fixed size，flex/flex 改 ratio。
(define (seam-apply-left l s E new-left fixed-side)
  (define axis (split-axis s))
  (case fixed-side
    [(left)
     (layout-pane-set-fixed l (leaf-pane-id (split-left s)) axis new-left)]
    [(right)
     (layout-pane-set-fixed l (leaf-pane-id (split-right s))
                             axis (- E new-left))]
    [else
     (layout-split-set-ratio l (split-id s) (/ new-left E))]))

;;; ════════════════ ratio / seam resize ════════════════

;; 离目标 pane 最近的、同轴且两侧都可见的祖先 split。
;; 隐藏 pane 所在的 split 不能调尺寸，要继续往上层找。
;; 返回 (cons split side)，side = 'left | 'right；没有则 #f。
(define (find-ancestor-split l n id axis)
  (cond
    [(not n) #f]
    [(leaf? n) #f]
    [else
     (define left (split-left n))
     (define right (split-right n))
     (define side
       (cond
         [(tree-has-leaf? left id) 'left]
         [(tree-has-leaf? right id) 'right]
         [else #f]))
     (cond
       [(not side) #f]
       [else
        (define child (if (eq? side 'left) left right))
        (or (find-ancestor-split l child id axis)
            (and (eq? (split-axis n) axis)
                 (layout-subtree-visible? l left)
                 (layout-subtree-visible? l right)
                 (cons n side)))])]))

;; 调整焦点 pane 自己的尺寸：
;;   left  -> 变窄    right -> 变宽
;;   up    -> 变高    down  -> 变矮
;; 当前面板在 split 左侧时，接缝右移会增大它；在右侧时符号相反。
(define (layout-pane-resize l area id dir #:config config #:step [step 1])
  (unless (and (exact? step) (integer? step) (positive? step))
    (error 'layout-pane-resize "step 要是正整数：~a" step))
  (define-values (axis amount)
    (case dir
      [(left)  (values 'lr (- step))]
      [(right) (values 'lr step)]
      [(up)    (values 'tb step)]
      [(down)  (values 'tb (- step))]
      [else
       (error 'layout-pane-resize
              "dir 要是 left/right/up/down：~a" dir)]))
  (define hit (find-ancestor-split l (layout-root l) id axis))
  (cond
    [(not hit) (values l #f)]
    [else
     (define s (car hit))
     (define side (cdr hit))
     (define delta (if (eq? side 'left) amount (- amount)))
     (layout-seam-resize l area (split-id s) delta #:config config)]))

(define (layout-split-set-ratio l sid ratio)
  (unless (and (real? ratio) (<= 0 ratio 1))
    (error 'layout-split-set-ratio "ratio 要在 [0,1]：~a" ratio))
  (define-values (root* changed?)
    (update-split (layout-root l) sid
                  (λ (s) (struct-copy split s [ratio ratio]))))
  (values (if changed? (struct-copy layout l [root root*]) l)
          changed?))

;; delta 是沿 split 轴的格数。flex/flex 改 ratio；一侧 fixed 时改 fixed size。
(define (layout-seam-resize l area sid delta #:config config)
  (define s (find-split (layout-root l) sid))
  (cond
    [(not s) (values l #f)]
    [(not (and (layout-subtree-visible? l (split-left s))
               (layout-subtree-visible? l (split-right s))))
     (values l #f)]
    [else
     (define axis (split-axis s))
     (define r (hash-ref (layout-split-rects l area) sid #f))
     (cond
       [(not r) (values l #f)]
       [else
        (define E (axis-extent r axis))
        (cond
          [(zero? E) (values l #f)]
          [else
           (define fixed-side (seam-fixed-side l s axis))
           (define b (seam-bounds l config s E))
           (cond
             [(not b) (values l #f)]
             [else
              (define lower (car b))
              (define upper (cdr b))
              (define cur (seam-start-left l s E fixed-side))
              (define new-left (max lower (min upper (+ cur delta))))
              (seam-apply-left l s E new-left fixed-side)])])])]))

;;; ════════════════ 拖动状态 ════════════════

;; 拖动只记录：哪条 split、从哪个指针位置开始、开始时 ratio / 左侧宽度 / fixed 侧。
;; move 用“从起点到当前的绝对 delta”，所以重复 move 不会累积错。
(struct drag
  (split-id axis start-row start-col start-ratio start-left fixed-side)
  #:transparent)

;; seam / solution 可由 layout-hit 传入，避免 press 路径重复 solve。
(define (layout-seam-drag-start l area row col
                                #:config config
                                #:seam [seam #f]
                                #:solution [solution #f])
  (define s* (or seam (layout-seam-at l area row col)))
  (cond
    [(not s*) #f]
    [else
     (define s (find-split (layout-root l) (seam-split-id s*)))
     (cond
       [(not s) #f]
       [else
        (define solution* (or solution (layout-solve l area)))
        (define r (hash-ref (layout-solution-split-rects solution*)
                            (split-id s) #f))
        (and r
             (let* ([axis (split-axis s)]
                    [E (axis-extent r axis)]
                    [fixed-side (seam-fixed-side l s axis)])
               (and (seam-bounds l config s E)
                    (drag (split-id s) axis row col (split-ratio s)
                          (seam-start-left l s E fixed-side)
                          fixed-side))))])]))

(define (layout-seam-drag-move l area d row col #:config config)
  (define s (find-split (layout-root l) (drag-split-id d)))
  (cond
    [(not s) (values l #f)]
    [else
     (define axis (drag-axis d))
     (define r (hash-ref (layout-split-rects l area) (drag-split-id d) #f))
     (cond
       [(not r) (values l #f)]
       [else
        (define E (axis-extent r axis))
        (cond
          [(zero? E) (values l #f)]
          [else
           (define fixed-side (drag-fixed-side d))
           (define b (seam-bounds l config s E))
           (cond
             [(not b) (values l #f)]
             [else
              (define lower (car b))
              (define upper (cdr b))
              (define delta (if (eq? axis 'lr)
                                (- col (drag-start-col d))
                                (- row (drag-start-row d))))
              (define start-left
                (if fixed-side
                    (drag-start-left d)
                    (round-ratio E (drag-start-ratio d))))
              (define new-left (max lower (min upper (+ start-left delta))))
              (seam-apply-left l s E new-left fixed-side)])])])]))

;;; ════════════════ 隐藏 / 显示 ════════════════

(define (parent-rect-for l area id)
  (define-values (parent side) (find-parent-split (layout-root l) id))
  (cond
    [parent
     (or (hash-ref (layout-split-rects l area) (split-id parent) #f)
         area)]
    [else area]))

(define (axis-size r axis)
  (axis-extent r axis))

(define (layout-pane-hide l area id #:config config)
  (define p (layout-pane l id))
  (cond
    [(or (not p) (pane-hidden? p)) (values l #f)]
    [(not (config-pane-hideable? config (pane-kind p))) (values l #f)]
    [else
     (define pass (layout-solve l area))
     (define r (hash-ref (layout-solution-pane-rects pass) id #f))
     (cond
       [(not r) (values l #f)]
       [else
        (define pr (parent-rect-for l area id))
        (define p* (pane-set-hidden p #t (restore r pr)))
        (define l1 (struct-copy layout l
                                [pane-map (hash-set (layout-pane-map l) id p*)]))
        (define l2 (if (equal? (layout-focus l1) id)
                       (layout-set-focus l1 (layout-focus-fallback l1 config id))
                       l1))
        (values l2 #t)])]))

(define (restore-ratio p axis)
  (define r (pane-restore p))
  (cond
    [(not r) 1/2]
    [else
     (define rr (restore-rect r))
     (define pr (restore-parent-rect r))
     (define old-E (axis-size pr axis))
     (define old-S (axis-size rr axis))
     (if (and old-E (> old-E 0))
         (/ old-S old-E)
         1/2)]))

(define (layout-pane-show l area id #:config [config empty-layout-config])
  (define p (layout-pane l id))
  (cond
    [(or (not p) (not (pane-hidden? p))) (values l #f)]
    [else
     (define p* (pane-set-hidden p #f))
     (define l1 (struct-copy layout l
                             [pane-map (hash-set (layout-pane-map l) id p*)]))
     (define-values (parent side) (find-parent-split (layout-root l1) id))
     (cond
       [(not parent) (values l1 #t)]
       [else
        (define axis (split-axis parent))
        (define solution (layout-solve l1 area))
        (define pr (hash-ref (layout-solution-split-rects solution)
                             (split-id parent) #f))
        (define E (and pr (axis-extent pr axis)))
        (cond
          [(or (not E) (zero? E)) (values l1 #t)]
          [else
           (define b (seam-bounds l1 config parent E))
           (cond
             [(not b) (values l #f)]     ; 没有合法尺寸：保持隐藏
             [else
              (define lower (car b))
              (define upper (cdr b))
              (define fixed (layout-pane-fixed-size l1 id axis))
              (define desired-left
                (if fixed
                    (if (eq? side 'left) fixed (- E fixed))
                    (let* ([r (restore-ratio p axis)]
                           [s (round-ratio E r)])
                      (if (eq? side 'left) s (- E s)))))
              (define new-left (max lower (min upper desired-left)))
              (cond
                [fixed
                 (define new-fixed (if (eq? side 'left) new-left (- E new-left)))
                 (layout-pane-set-fixed l1 id axis new-fixed)]
                [else
                 (layout-split-set-ratio l1 (split-id parent) (/ new-left E))])])])])]))

;;; ════════════════ 校验 ════════════════

;; 检查每个可见 pane 的当前 rect 是否满足 config 的 min / max。
;; → (listof (list pane-id axis actual min max))
(define (layout-validate l area config)
  (define pass (layout-solve l area))
  (append*
   (for/list ([(id r) (in-hash (layout-solution-pane-rects pass))])
     (define p (layout-pane l id))
     (define rule (config-pane-rule config (pane-kind p)))
     (define w (rect-w r))
     (define h (rect-h r))
     (append
      (cond
        [(< w (pane-rule-min-w rule))
         (list (list id 'w w (pane-rule-min-w rule) (pane-rule-max-w rule)))]
        [(and (pane-rule-max-w rule) (> w (pane-rule-max-w rule)))
         (list (list id 'w w (pane-rule-min-w rule) (pane-rule-max-w rule)))]
        [else '()])
      (cond
        [(< h (pane-rule-min-h rule))
         (list (list id 'h h (pane-rule-min-h rule) (pane-rule-max-h rule)))]
        [(and (pane-rule-max-h rule) (> h (pane-rule-max-h rule)))
         (list (list id 'h h (pane-rule-min-h rule) (pane-rule-max-h rule)))]
        [else '()])))))

(define (layout-valid? l area config)
  (null? (layout-validate l area config)))
