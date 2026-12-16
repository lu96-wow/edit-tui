#lang racket

;;; edit-tui/projection/geometry.rkt —— layout pane -> core render panel（纯）
;;;
;;; 两类投影：
;;;   layout->render-panels  渲染用：layout pane -> core render panel，view = pane-content.active
;;;                          （+ 焦点框，见 borders.rkt）
;;;   layout->hit-panels     命中 / 方向导航用：layout pane -> core render panel，
;;;                          view = app pane-id（不含焦点框）
;;;
;;; 另外提供鼠标内容区命中（去掉边框的相对坐标）和单个 pane 的内容区 rect。
;;; 几何、固定尺寸、隐藏、兄弟吸收在 layout/solve.rkt / layout/ops.rkt。

(require racket/list
         (prefix-in l: "../layout/tree.rkt")
         (prefix-in l: "../layout/solve.rkt")
         (prefix-in p: "../pane/model.rkt")
         (only-in "../../../rebuild/core/api/value.rkt" rect rect? rect-x rect-y rect-w rect-h rect-right rect-bottom rect-inset rect-inset-sides rect-contains?)
         (prefix-in r: "../../../rebuild/core/api/panel.rkt")
         "borders.rkt")

(provide layout->render-panels
         layout->hit-panels
         layout-hit
         (struct-out hit)
         layout-content-hit
         layout-content-rect)

(define (layout->render-panels layout area
                                #:view-object [view-object (λ (v) v)]
                                #:focus-pane [focus-pane #f]
                                #:focus-face [focus-face 'focused-border]
                                #:solution [solution #f])
  (define solution* (or solution (l:layout-solve layout area)))
  (define borders (effective-borders layout))
  (define panes
    (for/list ([id (in-list (l:layout-visible-pane-ids layout))])
      (define pane (l:layout-pane layout id))
      (define r (hash-ref (l:layout-solution-pane-rects solution*) id))
      (r:make-panel (view-object (p:pane-view pane))
                  r
                  (hash-ref borders id '())
                  #:face (p:pane-face pane)
                  #:weight (p:pane-weight pane))))
  ;; 焦点框放最后：同 weight 时列表靠后也赢（这里 weight 已经更大）
  (define frame (make-focus-frame layout solution* borders panes focus-pane focus-face))
  (if frame (append panes (list frame)) panes))

(define (layout->hit-panels layout area #:solution [solution #f])
  (define solution* (or solution (l:layout-solve layout area)))
  (define borders (effective-borders layout))
  (for/list ([id (in-list (l:layout-visible-pane-ids layout))])
    (define pane (l:layout-pane layout id))
    (define r (hash-ref (l:layout-solution-pane-rects solution*) id))
    (r:make-panel id
                r
                (hash-ref borders id '())
                #:face (p:pane-face pane)
                #:weight (p:pane-weight pane))))

;;; ---------- 鼠标命中：一次 solve 得到 pane / seam / 内容区 ----------
;;;
;;; 鼠标 press / scroll 需要同时判断：
;;;   1. 指针在哪个 pane 的 rect 里；
;;;   2. 是否在 seam 上；
;;;   3. 是否在某个 pane 的 content 区，及相对内容区坐标。
;;;
;;; 这三件事都依赖 layout-solve。这里统一成一次 layout-hit，
;;; 避免调用方分别调用 layout-pane-id-at / layout-seam-at /
;;; layout-content-hit 时重复 solve。
(struct hit
  (pane-id      ; 包含指针的 pane-id | #f
   content-pane-id ; 内容区包含指针的 pane-id | #f
   content-row   ; 相对内容区 0 基行：内容区外为 #f
   content-col   ; 相对内容区 0 基列：内容区外为 #f
   seam           ; 指针下的 seam | #f
   solution)      ; 同一帧的 layout-solution（给 seam drag 复用）
  #:transparent)

(define (pane-hit-id solution row col)
  (for/first ([(id r) (in-hash (l:layout-solution-pane-rects solution))]
              #:when (rect-contains? r col row))
    id))

;; 单个 pane 的内容区（去掉实际生效的边框；共享边由邻居画，所以用 effective-borders）。
(define (pane-content-rect solution borders id)
  (define r (hash-ref (l:layout-solution-pane-rects solution) id #f))
  (define bs (hash-ref borders id '()))
  (and r
       (rect-inset-sides r
                         (if (memq 'up bs) 1 0)
                         (if (memq 'right bs) 1 0)
                         (if (memq 'down bs) 1 0)
                         (if (memq 'left bs) 1 0))))

(define (content-hit-values solution borders order row col)
  (let loop ([ids order])
    (cond
      [(null? ids) (values #f #f #f)]
      [else
       (define id (car ids))
       (define content (pane-content-rect solution borders id))
       (cond
         [(and content (rect-contains? content col row))
          (values id (- row (rect-y content)) (- col (rect-x content)))]
         [else (loop (cdr ids))])])))

(define (layout-hit layout area row col #:solution [solution #f])
  (define solution* (or solution (l:layout-solve layout area)))
  (define borders (effective-borders layout))
  (define-values (cid crow ccol)
    (content-hit-values solution* borders
                        (l:layout-visible-pane-ids layout) row col))
  (hit (pane-hit-id solution* row col)
       cid crow ccol
       (for/first ([s (in-list (l:layout-solution-seams solution*))]
                   #:when (rect-contains? (l:seam-rect s) col row))
         s)
       solution*))

;;; ---------- 单个 pane 的内容区 rect ----------
;;;
;;; 拖动选区时指针会离开内容区（甚至离开 pane），这时也要能算出**相对于该
;;; pane 内容区**的坐标（可以为负 / 超出），再交给 engine 的 point 夹到最近
;;; 有效位置。不要用 layout-hit：它只回答「指针下面是谁」。
(define (layout-content-rect layout area pane-id #:solution [solution #f])
  (define solution* (or solution (l:layout-solve layout area)))
  (pane-content-rect solution* (effective-borders layout) pane-id))

;;; ---------- 内容区命中（兼容旧 API） ----------
;;;
;;; → (values pane-id row col) | (values #f #f #f)
;;; row / col 是相对内容区的 0 基坐标（已去掉边框），可直接喂给
;;; core 的 view-screen-position->point。点在边框 / 接缝上返回 #f。
(define (layout-content-hit layout area row col #:solution [solution #f])
  (define h (layout-hit layout area row col #:solution solution))
  (values (hit-content-pane-id h) (hit-content-row h) (hit-content-col h)))
