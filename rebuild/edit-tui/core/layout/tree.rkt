#lang racket

;;; edit-tui/core/layout/tree.rkt —— split tree + pane 资源 + 可见性 / 固定尺寸
;;;
;;; 状态：
;;;   layout = root + pane-map + focus + next-split-id
;;;   node   = leaf(pane-id) | split(id axis left right ratio)
;;;
;;; 只存结构 / 比例；rect 不进树（由 solve.rkt 算）。
;;; 本模块只做「数据 + 纯查询」，不做布局求解、不做结构编辑。

(require "../pane/model.rkt")

(provide
 (struct-out leaf)
 (struct-out split)
 (struct-out layout)
 empty-layout
 layout-empty?
 layout-node?
 layout-tree?
 make-layout
 make-leaf
 layout-pane
 layout-pane-resources
 layout-pane-for-view
 layout-pane-ids
 layout-pane-add
 layout-pane-add-view
 layout-pane-update
 layout-set-focus
 layout-solve-key
 layout-pane-view-ids
 layout-pane-active-view
 layout-pane-set-active-view
 layout-pane-cycle-active-view
 leaf-visible?
 layout-subtree-visible?
 layout-pane-visible?
 node-fixed-size
 layout-pane-fixed-size
 layout-visible-pane-ids
 first-visible-pane-id)

;;; ════════════════ 节点 ════════════════

(struct leaf (pane-id) #:transparent)
(struct split (id axis left right ratio) #:transparent)
;; ratio : first child 在 flex 分配中的占比（0..1）
;;         任一边 fixed 时忽略。

(struct layout (root pane-map focus next-split-id) #:transparent)
;; pane-map : (hash/c pane-id pane)

(define empty-layout (layout #f (hash) #f 0))

(define (layout-empty? l) (not (layout-root l)))
(define (layout-node? x) (or (leaf? x) (split? x)))
(define (layout-tree? x) (or (not x) (layout-node? x)))

(define (make-layout #:root [root #f]
                     #:panes [panes (hash)]
                     #:focus [focus #f]
                     #:next-split-id [next-split-id 0])
  (layout root panes focus next-split-id))

(define (make-leaf pane-id)
  (when (not pane-id)
    (error 'make-leaf "pane-id 不能是 #f"))
  (leaf pane-id))

;;; ════════════════ pane 资源 ════════════════

(define (layout-pane l id)
  (hash-ref (layout-pane-map l) id #f))

(define (layout-pane-resources l)
  (hash-values (layout-pane-map l)))

;; 哪个 pane 当前挂着这个 view（反向查询，给“聚焦已有 view”用）。
(define (layout-pane-for-view l vid)
  (for/first ([p (in-list (layout-pane-resources l))]
              #:when (memv vid (pane-views p)))
    (pane-id p)))

(define (layout-pane-ids l)
  (hash-keys (layout-pane-map l)))

(define (layout-pane-add l p)
  (when (layout-pane l (pane-id p))
    (error 'layout-pane-add "pane id 已存在：~a" (pane-id p)))
  (struct-copy layout l
               [pane-map (hash-set (layout-pane-map l) (pane-id p) p)]))

(define (layout-pane-add-view l id vid)
  (layout-pane-update l id
    (λ (p)
      (define views (if (memv vid (pane-views p))
                        (pane-views p)
                        (append (pane-views p) (list vid))))
      (pane-set-views p views vid))))

(define (layout-pane-update l id f)
  (define p (layout-pane l id))
  (cond
    [(not p) (values l #f)]
    [else
     (values (struct-copy layout l
                          [pane-map (hash-set (layout-pane-map l) id (f p))])
             #t)]))

(define (layout-set-focus l id)
  ;; 焦点没变时保留同一个 layout 对象，布局求解缓存可以继续命中。
  (if (equal? (layout-focus l) id)
      l
      (struct-copy layout l [focus id])))

;; layout-solve 只依赖结构（root + pane-map）和 area，不依赖 focus / next-split-id。
;; key 的两个字段用 eq? 比较：focus 变化时 key 不变。
(define (layout-solve-key l)
  (and l (cons (layout-root l) (layout-pane-map l))))

;;; ════════════════ pane 内的 view 顺序切换 ════════════════

(define (layout-pane-view-ids l id)
  (define p (layout-pane l id))
  (if p (pane-views p) '()))

(define (layout-pane-active-view l id)
  (define p (layout-pane l id))
  (and p (pane-active p)))

;; → (values layout' ok?)
(define (layout-pane-set-active-view l id view-id)
  (define p (layout-pane l id))
  (cond
    [(not p) (values l #f)]
    [(not (memq view-id (pane-views p))) (values l #f)]
    [else
     (layout-pane-update l id (λ (p) (pane-set-active p view-id)))]))

;; 顺序切换：step = 1 下一个，-1 上一个。
;; → (values layout' ok?)
(define (layout-pane-cycle-active-view l id [step 1])
  (define p (layout-pane l id))
  (cond
    [(not p) (values l #f)]
    [(null? (pane-views p)) (values l #f)]
    [else
     (define views (pane-views p))
     (define n (length views))
     (define cur (pane-active p))
     (define idx (or (for/first ([v (in-list views)] [i (in-naturals)]
                                 #:when (eq? v cur))
                       i)
                     0))
     (define next (list-ref views (modulo (+ idx step) n)))
     (layout-pane-update l id (λ (p) (pane-set-active p next)))]))


;;; ════════════════ 可见性 / 固定 ════════════════

(define (leaf-visible? l leaf)
  (define p (layout-pane l (leaf-pane-id leaf)))
  (and p (pane-visible? p)))

(define (layout-subtree-visible? l n)
  (cond
    [(not n) #f]
    [(leaf? n) (leaf-visible? l n)]
    [else (or (layout-subtree-visible? l (split-left n))
              (layout-subtree-visible? l (split-right n)))]))

(define (layout-pane-visible? l id)
  (define p (layout-pane l id))
  (and p (pane-visible? p)))

(define (node-fixed-size l n axis)
  (cond
    [(leaf? n)
     (define p (layout-pane l (leaf-pane-id n)))
     (and p
          (pane-visible? p)
          (case axis
            [(lr) (pane-fixed-w p)]
            [(tb) (pane-fixed-h p)]
            [else (error 'node-fixed-size "axis 要是 'lr 或 'tb：~a" axis)]))]
    [else #f]))

(define (layout-pane-fixed-size l id axis)
  (define p (layout-pane l id))
  (and p
       (case axis
         [(lr) (pane-fixed-w p)]
         [(tb) (pane-fixed-h p)]
         [else (error 'layout-pane-fixed-size "axis 要是 'lr 或 'tb：~a" axis)])))


;; 树序的可见 pane id
(define (layout-visible-pane-ids l)
  (define out '())
  (define (walk n)
    (cond
      [(not n) (void)]
      [(leaf? n) (when (layout-subtree-visible? l n)
                   (set! out (cons (leaf-pane-id n) out)))]
      [else (walk (split-left n)) (walk (split-right n))]))
  (walk (layout-root l))
  (reverse out))

(define (first-visible-pane-id l)
  (for/first ([id (in-list (layout-visible-pane-ids l))]) id))

