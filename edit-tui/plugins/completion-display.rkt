#lang racket

;;; edit-tui/plugins/completion-display.rkt —— 补全弹窗纯显示逻辑
;;;
;;; 这里只做显示组合：给定候选列表 / 选中下标 / 可用矩形 / 光标屏幕位置 / 旧滚动位置，
;;; 算出弹窗矩形、可视窗口、可见行文本、face 与选中行相对于窗口的行号。
;;; 不读取 world，不修改插件状态；补全数据逻辑（候选、index、job/timer）留在
;;; plugins/completion.rkt，通过本模块组合成显示结果。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt")

(provide fit-line
         popup-geometry
         visible-window
         layout-popup
         (struct-out popup-layout))

(struct popup-layout
  (rect          ; 外框 rect（含边框）
   inner-width   ; 内容宽度
   inner-height  ; 内容高度 / 可视窗口行数
   scroll-start  ; 可视窗口第一行在 candidates 中的下标
   lines         ; 可见行（已按 inner-width 截断/补齐）
   faces         ; 与 lines 对齐的 face
   cursor-row)   ; 选中行在可见窗口内的行号
  #:transparent)

(define (fit-line s width)
  (define w (max 0 width))
  (define out
    (let loop ([cs (string->list s)] [used 0] [acc '()])
      (cond
        [(null? cs) (list->string (reverse acc))]
        [else
         (define cw (char-display-width (car cs)))
         (cond
           [(> (+ used cw) w) (list->string (reverse acc))]
           [else (loop (cdr cs) (+ used cw) (cons (car cs) acc))])])))
  (define used (string-display-width out))
  (string-append out (make-string (max 0 (- w used)) #\space)))

;; candidates : (listof string)
;; content-rect : 编辑区 content rect
;; cursor-pos : (cons row col)，光标在 content-rect 内的相对位置
;; -> (values outer-rect inner-width inner-height) | (values #f #f #f)
(define (popup-geometry candidates content-rect cursor-pos)
  (cond
    [(or (not content-rect) (not cursor-pos) (null? candidates))
     (values #f #f #f)]
    [else
     (define max-w
       (for/fold ([m 1]) ([x (in-list candidates)])
         (max m (string-display-width x))))
     (define outer-w (max 4 (min (+ max-w 2) (rect-w content-rect))))
     (define inner-w (max 1 (- outer-w 2)))
     (define cursor-x (+ (rect-x content-rect) (cdr cursor-pos)))
     (define cursor-y (+ (rect-y content-rect) (car cursor-pos)))
     (define below-y (add1 cursor-y))
     (define below-space (max 0 (- (rect-bottom content-rect) below-y)))
     (define above-space (max 0 (- cursor-y (rect-y content-rect))))
     (define desired (length candidates))
     (define below-cap (max 0 (- below-space 2)))
     (define above-cap (max 0 (- above-space 2)))
     (define use-below?
       (cond
         [(>= below-cap desired) #t]
         [(>= above-cap desired) #f]
         [else (>= below-cap above-cap)]))
     (define cap (if use-below? below-cap above-cap))
     (define inner-h (min desired cap))
     (cond
       [(<= inner-h 0) (values #f #f #f)]
       [else
        (define outer-h (+ inner-h 2))
        (define x (max (rect-x content-rect)
                       (min cursor-x (- (rect-right content-rect) outer-w))))
        (define y (if use-below?
                      below-y
                      (- cursor-y outer-h)))
        (define y* (max (rect-y content-rect)
                        (min y (- (rect-bottom content-rect) outer-h))))
        (values (rect x y* outer-w outer-h) inner-w inner-h)])]))

;; 纯可视窗口：选中项超出底部时下移一行；移回上方时同样保持选中项在窗口内。
;; count / index / height / scroll-start -> (values start end)
(define (visible-window count index height scroll-start)
  (define h (max 1 height))
  (cond
    [(<= count 0) (values 0 0)]
    [(<= count h) (values 0 count)]
    [else
     (define idx (max 0 (min index (sub1 count))))
     (define max-start (- count h))
     (define start0 (max 0 (min scroll-start max-start)))
     (define start
       (cond
         [(< idx start0) idx]
         [(>= idx (+ start0 h)) (min max-start (add1 (- idx h)))]
         [else start0]))
     (values start (min count (+ start h)))]))

;; 组合几何 + 可视窗口 + 行渲染；不修改任何外部状态。
;; 光标/补全锚点不可见（例如编辑区滚动出视口）时返回 #f，由调用方隐藏 popup。
(define (layout-popup candidates index content-rect cursor-pos
                      [scroll-start 0])
  (define-values (r inner-w inner-h)
    (popup-geometry candidates content-rect cursor-pos))
  (cond
    [(not r) #f]
    [else
     (define count (length candidates))
     (define idx (max 0 (min index (sub1 count))))
     (define-values (start end)
       (visible-window count idx inner-h scroll-start))
     (define visible
       (for/list ([c (in-list candidates)]
                  [i (in-naturals)]
                  #:when (and (>= i start) (< i end)))
         c))
     (define lines
       (for/list ([c (in-list visible)]) (fit-line c inner-w)))
     (define cursor-row (- idx start))
     (define faces
       (for/list ([i (in-range (length lines))])
         (if (= i cursor-row) 'completion-selected 'completion)))
     (popup-layout r inner-w inner-h start lines faces cursor-row)]))
