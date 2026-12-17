#lang racket

;;; edit-tui/pane/model.rkt —— pane 资源
;;;
;;; pane 资源 = 一块面板的内容 + 固定尺寸策略 + 隐藏恢复信息。
;;; 它不存布局位置：rect 由 layout-solve 计算。
;;;
;;; views   : 这个 pane 里挂的 view（顺序 = Tab 顺序）
;;; active  : 当前显示的 view；#f = 空 pane
;;; fixed-w : #f | 非负整数；固定宽度
;;; fixed-h : #f | 非负整数；固定高度
;;; hidden? : 是否从渲染列表移除
;;; restore : 隐藏时记录的 (rect . parent-rect)，用于按比例放回
;;;
;;; 只有 active 在 views 里，pane 才有内容。

(provide (struct-out pane)
         (struct-out restore)
         make-pane
         make-empty-editor-pane
         pane-view
         pane-visible?
         pane-set-views
         pane-set-active
         pane-set-fixed
         pane-set-face
         pane-set-hidden
         pane-set-restore)

(struct restore (rect parent-rect) #:transparent)

(struct pane
  (id kind views active fixed-w fixed-h hidden? restore borders face weight)
  #:transparent)

(define (check-size-value who v)
  (unless (or (not v) (and (exact? v) (integer? v) (>= v 0)))
    (error who "fixed 尺寸要 #f 或非负整数：~a" v)))

(define (make-pane id kind
                    #:views [views '()]
                    #:active [active #f]
                    #:fixed-w [fixed-w #f]
                    #:fixed-h [fixed-h #f]
                    #:hidden? [hidden? #f]
                    #:restore [restore #f]
                    #:borders [borders '()]
                    #:face [face 'window-border]
                    #:weight [weight 0])
  (when (not id)
    (error 'make-pane "pane id 不能是 #f"))
  (unless (symbol? kind)
    (error 'make-pane "kind 要是 symbol：~a" kind))
  (unless (list? views)
    (error 'make-pane "views 要是 list：~a" views))
  (when (and active (not (memq active views)))
    (error 'make-pane "active 必须在 views 里：~a" active))
  (check-size-value 'make-pane fixed-w)
  (check-size-value 'make-pane fixed-h)
  (unless (boolean? hidden?)
    (error 'make-pane "hidden? 要是 bool：~a" hidden?))
  (unless (or (not restore) (restore? restore))
    (error 'make-pane "restore 要是 restore 或 #f：~a" restore))
  (unless (list? borders)
    (error 'make-pane "borders 要是 list：~a" borders))
  (pane id kind views active fixed-w fixed-h hidden? restore
         borders face weight))

(define (make-empty-editor-pane id
                                 #:borders [borders '()]
                                 #:face [face 'window-border]
                                 #:weight [weight 0])
  (make-pane id 'editor
              #:views '()
              #:active #f
              #:borders borders
              #:face face
              #:weight weight))

(define (pane-view p)
  (and (pane? p) (pane-active p)))

(define (pane-visible? p)
  (and (pane? p) (not (pane-hidden? p))))

(define (pane-set-views p views [active (and (pair? views) (car views))])
  (unless (list? views)
    (error 'pane-set-views "views 要是 list：~a" views))
  (when (and active (not (memq active views)))
    (error 'pane-set-views "active 必须在 views 里：~a" active))
  (struct-copy pane p [views views] [active active]))

(define (pane-set-active p active)
  (when (and active (not (memq active (pane-views p))))
    (error 'pane-set-active "active 必须在 views 里：~a" active))
  (struct-copy pane p [active active]))

(define (pane-set-fixed p axis value)
  (check-size-value 'pane-set-fixed value)
  (case axis
    [(w) (struct-copy pane p [fixed-w value])]
    [(h) (struct-copy pane p [fixed-h value])]
    [else (error 'pane-set-fixed "axis 要是 'w 或 'h：~a" axis)]))

(define (pane-set-face p face)
  (struct-copy pane p [face face]))

(define (pane-set-hidden p hidden? [restore-value #f])
  (unless (boolean? hidden?)
    (error 'pane-set-hidden "hidden? 要是 bool：~a" hidden?))
  (struct-copy pane p [hidden? hidden?] [restore restore-value]))

(define (pane-set-restore p restore-value)
  (unless (or (not restore-value) (restore? restore-value))
    (error 'pane-set-restore "restore 要是 restore 或 #f：~a" restore-value))
  (struct-copy pane p [restore restore-value]))
